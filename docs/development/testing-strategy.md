# Beamtalk Testing Strategy

This document describes the testing approach for the Beamtalk compiler and runtime.

## Overview

Beamtalk uses a multi-layered testing strategy covering the Rust compiler, Erlang runtime, and language features:

| Layer | Technology | Location | Purpose |
|-------|------------|----------|---------|
| Unit Tests | Rust `#[test]` | `crates/*/src/*.rs` | Test individual functions and modules |
| Snapshot Tests | insta | `test-package-compiler/` | Validate parser and semantic output, and one function or clause of the generated Core Erlang |
| Compilation Tests | erlc | `test-package-compiler/` | Verify generated Core Erlang compiles |
| **Stdlib Tests** | **EUnit (compiled)** | **`stdlib/bootstrap-test/*.btscript`** | **Bootstrap primitive validation (no REPL needed)** |
| **BUnit Tests** | **EUnit (TestCase)** | **`stdlib/test/*.bt`** | **Language feature tests via TestCase (`beamtalk test`)** |
| Runtime Unit Tests | EUnit | `runtime/apps/beamtalk_runtime/test/*_tests.erl` | Test Erlang runtime modules |
| Codegen Simulation Tests | EUnit | `runtime/apps/beamtalk_runtime/test/beamtalk_codegen_simulation_tests.erl` | Simulate compiler output, test runtime behavior |
| REPL Protocol Tests (Rust) | Rust + REPL | `tests/repl-protocol/` | REPL TCP-protocol integration tests |
| Parity Tests | Rust + REPL/MCP/CLI/LSP | `tests/parity/` (cases) + `crates/beamtalk-parity-tests/` (harness) | Cross-surface equivalence checks (BT-2077) |

## Running Tests

### Quick Check (CI equivalent)

```bash
just ci                  # Everything ci.yml runs (minus the CI-only list), independent groups in parallel; ~70 min on 4 cores (was ~87 min serial, with fewer checks)
just ci-serial           # The same groups one after another, for a failure that only shows in parallel
just ci-changed          # The same recipes, skipping the slow suites whose paths the diff leaves untouched
```

Or individual steps:
```bash
cargo build --all-targets
cargo clippy --all-targets -- -D warnings
cargo fmt --all -- --check
just test-rust           # fast tier: cargo-nextest over every test binary (minus the corpus tier) + doctests
just test-rust-shard 2   # one `slice:2/N` shard of the fast tier, as CI's `test-rust (2)` runs it (N = the `test-rust` row's `shards` in `scripts/ci/ci-table.toml`)
just check-rust-linux-partition  # proves the N shards together run every fast-tier test exactly once
just test-benches-smoke  # criterion benches in test mode, one pass each (~1-2 min serial); nightly only, not in `ci` (BT-3886)
just test-perf-smoke     # runtime/perf escripts run once with tiny counts, so they cannot rot silently (BT-5059), plus the super-vs-self cost ratio, counted in reductions (BT-6596, BT-6619); nightly only, not in `ci`
just test-corpus         # slow tier: the state-threading agreement/corpus proofs (~10 min); `ci-changed` runs it only when `scripts/ci/corpus-gate.sh` matches the diff (the compiler crates, `stdlib/`, `examples/`, the runtime's shared test fixtures); CI runs it (`corpus.yml`) on every push to `main` and on a PR labelled `ci:corpus`, whatever the paths
just test-stdlib         # Bootstrap expression tests (fast, ~14s)
just test-bunit          # BUnit TestCase tests (grows continuously — see "BUnit Tests" below for a count command)
just test-parity         # Cross-surface parity tests (BT-2077, ~30s)
just test-repl-protocol  # REPL TCP-protocol tests (slower, ~50s)
```

The corpus tier runs under cargo-nextest, one process per test, so its wall
time is floored by its longest test, not by its total. A corpus proof that
enumerates a shared list (frames, shapes, constructs, contexts) is split into
one `#[test]` per *family* of that list with `beamtalk_core::per_family_tests!`
(`crates/beamtalk-core/src/test_helpers/corpus_families.rs`, BT-3888): each
per-family test runs the same check over its slice, and the macro also emits a
partition test that fails when the families skip an entry, overlap, or lack a
test, so the split is a partition of the former loop, never a reduction of it.
Keep each per-family test well under a minute on 4 cores (nextest prints `SLOW`
at 60 s): split a family further rather than trimming its product.

### Code Coverage

Generate coverage reports for both Rust and Erlang tests:

**Rust coverage:**
```bash
just coverage-rust             # HTML report at target/llvm-cov/html/index.html
just coverage-open             # open that report in a browser
just coverage-rust-cobertura   # Cobertura XML (coverage.cobertura.xml), what the coverage-rust CI leg publishes
```
Both run the private `_coverage-rust-run-tests` recipe: a `cargo llvm-cov nextest` pass over the
fast tier (the `corpus_tests` slow tier left out) and, beside it, a pass over the `--ignored` suites
that spawn a REPL or BEAM node. That second pass runs each test binary with one test at a time and up to three
binaries side by side, each lane with its own epmd (`coverage-live-suites` in
`scripts/ci/just_recipes.py`, BT-7237). The tests it skips, each with its reason, are the
`coverage_rust_skip` list in the Justfile.

**Erlang coverage:**
```bash
# Runs unit + E2E + stdlib suites under cover, merges, and generates XMLs
just coverage-all
```

**Elixir coverage (LiveView IDE, `editors/liveview`):**
```bash
just coverage-liveview
```
Uses Elixir's built-in `mix test --cover` (OTP's `:cover` — the same tool
family as `coverage-runtime`'s `rebar3 cover`, so no extra Hex dependency like
`excoveralls` is needed). `test_coverage` in `editors/liveview/mix.exs`
configures `ignore_modules` (currently just `BtAttachWeb.Layouts`, a pure
`embed_templates` boilerplate module with no logic) and the pass/fail
`summary: [threshold: ...]` floor — nested under `:summary`, since
`Mix.Tasks.Test.Coverage` only reads `:threshold` from there, not from the
top-level `test_coverage` options. The `liveview` CI job runs `mix test
--cover` directly, so PRs get the threshold enforced as a real gate; a
separate `coverage` job in `liveview.yml` (push-to-`main` only) publishes
the `elixir-coverage.json` badge, through the same
`scripts/ci/publish-coverage-badge.sh` that `coverage.yml`'s `publish-coverage`
job uses for the Rust and Erlang badges (measured by its `coverage-rust`
and `coverage-erlang` legs).

The threshold started at 55 (floor below the ~60% baseline measured in
BT-3288). After the WorkspaceLive decomposition and direct-test issues
(BT-3290's children, BT-3291–BT-3298) landed, total coverage measured
~82.7%; BT-3299 raised the floor to 78 — a few points of headroom below
that new baseline, not the measured number itself — mirroring the original
"floor below baseline" approach.

The Erlang coverage badge blends all four runtime apps —
`beamtalk_runtime`, `beamtalk_workspace`, `beamtalk_stdlib`, and
`beamtalk_compiler`. The `beamtalk_stdlib` figure reflects only the
hand-written FFI `.erl` modules: the `bt@*` compiled-Beamtalk modules
carry no Erlang abstract code (`erlc +from_core` emits empty abstract
forms), so `cover` cannot instrument them and they are auto-excluded
(BT-1672). They are exercised instead by the `.bt` BUnit suite.

#### Integration-shaped modules (BT-2389)

Some modules are only reached by a live external client, not by the
TCP `repl_protocol` E2E suite or plain unit tests:

- **`beamtalk_ws_handler`** — the Cowboy WebSocket handler for the REPL
  protocol (used by MCP/LSP/browser clients). Its callbacks (`init/2`,
  `websocket_init/1`, `websocket_handle/2`, `websocket_info/2`,
  `terminate/3`) are largely pure frame-builders over a `#ws_state{}`
  record. Rather than stand up a live WS client, they are driven
  **directly** by EUnit: the record is shared via
  `apps/beamtalk_workspace/include/beamtalk_ws_state.hrl`, and tests
  construct handler state + decode real protocol messages
  (`beamtalk_repl_protocol:decode/1`) to exercise each clause. The
  post-auth `create_session`/resume paths use a lightweight fixture that
  starts only `beamtalk_session_sup`. This is deterministic and needs no
  socket.
- **`beamtalk_build_worker`** — its pure compilation helpers
  (`compile_core_erlang/1`, `compile_core_file/2`, `compile_modules/2`,
  `handle_read_specs/1`) are unit-tested via `-ifdef(TEST)` exports; only
  the escript stdin loop (`main/0`/`compile_loop/0`) needs a real port.
- **`beamtalk_compiler_port` / `beamtalk_compiler_server`** — success
  paths are covered by live-port integration EUnit tests (they spawn the
  real Rust compiler port).

> **Standalone suites run too:** `coverage-runtime` and `test-runtime` run
> the generated EUnit test set (see
> [Erlang Runtime Unit Tests](#5-erlang-runtime-unit-tests)), so a
> standalone suite in `test/` (e.g. a `*_callbacks_tests` module with no
> `src/` counterpart) runs and its coverage reaches the merged badge just
> like a `Module_tests` companion's.

**Genuinely unreachable (documented out-of-scope, not forced):** the
`create_session` `{error, Reason}` arm (the session supervisor's
`simple_one_for_one` child start does not fail deterministically), the
`actor_snapshot_frames/0` live-registry branch, the `compile_core_file/2`
beam-write-error arm, and root-only `permission_denied` / TOCTOU
`error:badarg` / `exit:{noproc}` defensive catches in `beamtalk_file`.

Coverage reports are saved to:
- Rust HTML: `target/llvm-cov/html/index.html`
- Erlang HTML: `runtime/_build/test/cover/index.html`
- Elixir HTML: `editors/liveview/cover/index.html`
- Rust Cobertura XML: `coverage.cobertura.xml`
- Erlang Cobertura XML: one per app under `runtime/_build/test/covertool/` (`beamtalk_runtime`, `beamtalk_workspace`, `beamtalk_stdlib`, `beamtalk_compiler`)

**CI Integration:**

The Nightly Coverage workflow (`coverage.yml`) measures coverage in two
parallel legs, `coverage-rust` and `coverage-erlang`. It runs once a day on
`main` (05:00 UTC), not on every PR or merge: re-running both suites
instrumented costs about 65 runner-minutes (BT-5356 measurement), which competed with PR jobs for
runners (BT-4609). A failed leg is triaged like a red `main` by
`ci-triage.yml`. To exercise a coverage-recipe change before it merges,
dispatch the workflow on the branch: `gh workflow run coverage.yml --ref
<branch>`. Each leg writes its report to the GitHub Actions job summary and
uploads it as an artifact.

**Coverage does not reuse the PR/nightly test output (BT-6051).** The legs
run the suites again because the output of an uninstrumented run cannot stand in
for them: `coverage-rust` needs a build instrumented by `cargo llvm-cov` (a
different compile of every crate, so a different `target/`), and `coverage-erlang`
needs the modules `cover`-compiled in the node that runs the tests, which writes the
`.coverdata` the report reads. Neither can be recovered from a plain run's
artifacts, so the run stays as it is and costs what it did, once a day.

On a run of `main`, `publish-coverage` then updates the Rust and Erlang
badges on the `badges` branch from whatever report each leg produced — even
when a leg failed its threshold, in which case its badge goes red. A leg
that produced no report at all leaves its badge unchanged.

The run's red/green signal is the `coverage-status` job, which fails unless
both legs succeeded. A job killed by its job-level timeout concludes
`cancelled`, and GitHub rolls any cancelled job up as a cancelled run (grey)
even when another job fails; `ci-triage.yml` triages `failure`, so before
BT-5356 the Rust leg timed out on most nights and the run looked grey with a
stale badge. The long steps therefore carry their own `timeout-minutes` (a
step timeout is a plain failure) and the job timeouts are only a backstop;
`ci-triage.yml` also triages a cancelled scheduled run of this workflow. Each
leg prints its wall time and warns above a budget of 75% of its job timeout
(`coverage-rust` 52 of 70 min, `coverage-erlang` 37 of 50 min), so growth
shows up before it becomes a timeout. `coverage-rust` also lists its slowest
test binaries in its job summary (nextest's `coverage` profile,
`.config/nextest.toml`).

**Artifacts** (30-day retention; these are the only copies of the nightly
reports, so read them from the latest successful `coverage.yml` run, not from
the old `coverage-reports` artifact of `ci.yml`, which stopped in BT-4609):

| Artifact | Produced by | Contents |
|----------|-------------|----------|
| `rust-coverage-reports` | `coverage-rust` | `coverage.cobertura.xml`, `rust-coverage-results.md` |
| `erlang-coverage-reports` | `coverage-erlang` | `erlang-coverage-results.md`, `cover/index.html`, `cover/aggregate/*.html`, `covertool/*.xml` (one per runtime app) |

**Coverage Thresholds:**

The line-coverage floors are defined once, as `RUST_LINE_COVERAGE_MIN` and
`ERLANG_LINE_COVERAGE_MIN` in `coverage.yml`'s workflow `env`.

| Metric | Minimum | Target | Action if Below Minimum |
|--------|---------|--------|------------------------|
| Rust Line Coverage | 70% | 80% | Fail the `coverage-rust` leg; red badge |
| Erlang Line Coverage | 50% | — | Fail the `coverage-erlang` leg; red badge |
| Branch Coverage (Rust 80%, Erlang 60%) | — | — | Warning in the job log |
| Unit Test Coverage | 80% | 90% | Flag in PR review |

**Current coverage:** read the Rust and Erlang badges (published to the `badges` branch by
`publish-coverage`) or the job summary of the latest `coverage.yml` run. The figures this section
used to quote (BT-136: Rust 81.98%, Erlang 34%) were years old and below today's Erlang floor.

**Target Coverage:**
- Rust unit tests: >90% line coverage
- Overall: >80% coverage for all test types

**Note:** The Rust tests the coverage run skips are the `coverage_rust_skip` list in the Justfile;
each needs a prerequisite the coverage job does not set up (a Dialyzer PLT, a live epmd, a
built release), and the comment above the list gives the reason for each.

### Erlang Runtime Tests

```bash
cd runtime
rebar3 eunit
```

### Individual Test Suites

```bash
# Just compiler snapshot tests
cargo test -p test-package-compiler

# Just core library unit tests
cargo test -p beamtalk-core

# Specific Erlang test module
cd runtime && rebar3 eunit --module=beamtalk_actor_tests
```

---

## Test Types

### 1. Rust Unit Tests

Standard Rust `#[test]` functions colocated with the code they test.

**Location:** `crates/*/src/*.rs` (in `#[cfg(test)] mod tests { ... }`)

**Count:** grows continuously (thousands, the large majority in `beamtalk-core`) — get the current total with:
```bash
grep -r '#\[test\]' crates --include='*.rs' | wc -l
```

**Example** ([lexer.rs](../../crates/beamtalk-core/src/source_analysis/lexer.rs)):
```rust
#[test]
fn lex_integers() {
    assert_eq!(
        lex_kinds("42 0 123 16rFF 2r1010"),
        vec![
            TokenKind::Integer("42".into()),
            TokenKind::Integer("0".into()),
            TokenKind::Integer("123".into()),
            TokenKind::Integer("16rFF".into()),
            TokenKind::Integer("2r1010".into()),
        ]
    );
}
```

**What they test:**
- Lexer token generation
- Parser AST construction
- Code generation helpers
- Type conversions
- Error handling

---

### 2. Compiler Snapshot Tests

Snapshot tests validate the compiler's output at the parse and analysis stages, and pin the *one* function or clause of Core Erlang that a case exists to exercise. Changes are reviewed in PRs.

**Location:** `test-package-compiler/`

**Test cases:** `test-package-compiler/cases/*/main.bt`

**Snapshots:** `test-package-compiler/tests/snapshots/`

**Generated tests per case:**
| Test | Snapshot File | Purpose |
|------|---------------|---------|
| `test_{case}_parser` | none (round trip), `*_parser_diagnostics.snap`, or `*_parser.snap` | Parse → unparse → re-parse round trip; a compact diagnostics snapshot for cases with parse errors; the full AST dump only for the `PARSER_DUMP_CASES` that exercise error recovery |
| `test_{case}_semantic` | `*_semantic.snap` (only if the case has errors) | Semantic error diagnostics |
| `test_{case}_codegen` | see below | Generated Core Erlang |
| `test_{case}_compiles` | (none) | Verifies `erlc +from_core` succeeds |

There is deliberately **no lexer snapshot**: the lexer is covered by unit and property tests in `beamtalk-core`.

**Codegen tests are targeted, not whole-file (BT-6050).** A whole-module Core Erlang snapshot is 20-170 KB, almost all of it runtime boilerplate every module shares. Almost any codegen change rewrote dozens of them, nobody could read the diff, and they were accepted unread. A case therefore does one of:

- **Targeted assertions** (preferred): `test-package-compiler/tests/compiler_tests/targeted.rs` has a function per case that extracts the function the case exists to pin (`Core::function`, `Core::actor_method`) and asserts its shape by name, with `assert_has` / `assert_lacks` / `assert_in_order` and a message that says which behaviour broke. `test_{case}_compiles` still proves the whole module goes through `erlc`.
- **A snapshot of one function** (`snapshot_function`, named `{case}_codegen_{label}.snap`) when the exact text is the point.
- **erlc-compiles only**, for a case whose subject is parsing or analysis; its `_parser` / `_semantic` snapshot is the pin.

No case keeps a whole-file `_codegen.snap`, and `test_{case}_codegen` fails if one reappears or if a new case has neither a check in `targeted.rs` nor an `ERLC_ONLY` entry naming the snapshot that pins it. The threading-matrix cases (`foldl_*`, `letrec_*`, `while_true_simple`, ...) assert each user method's *threading features* (fold, `letrec`, bare `_AccSt` accumulator, map-shaped `StateAcc`, actor cell write, NLR throw) and snapshot only those methods as `{case}_codegen_methods.snap`.

**Whole-output regression is `just core-diff`'s job**, not a snapshot's: it compares the generated `.core` for the whole corpus between a base and a branch (see [§7b Corpus `.core` diff harness](#7b-corpus-core-diff-harness-bt-3509)). Reach for a targeted assertion when a behaviour needs a *named* guard, and for `core-diff` when you want to know what a refactor changed.

**Adding a new test case:**
```bash
# 1. Create test directory
mkdir -p test-package-compiler/cases/my_feature

# 2. Add source file
cat > test-package-compiler/cases/my_feature/main.bt << 'EOF'
// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

// Test description
myMethod := [ ^42 ]
EOF

# 3. Generate snapshots
cargo test -p test-package-compiler

# 4. Review and accept
cargo insta review
```

**Managing snapshots:**
```bash
cargo insta review    # Interactive review
cargo insta accept    # Accept all pending
cargo insta reject    # Reject all pending
```

---

### 3. Compilation Verification Tests

These tests verify that generated Core Erlang actually compiles with `erlc`.

**Location:** `test-package-compiler/tests/compiler_tests.rs` (`test_codegen_compiles`)

**Process:**
1. Parse Beamtalk source
2. Generate Core Erlang
3. Write to temp file
4. Run `erlc +from_core`
5. Assert compilation succeeds

**Skipping:** A missing `erlc` skips these tests locally and **fails** them when `CI` or
`BEAMTALK_REQUIRE_ERLANG` is set (BT-5034). One helper owns that decision:
`beamtalk_core::test_helpers::test_support::skip_or_fail`, reached through `erlc_available()`,
`erlang_available()`, `installed_otp_release()` and `erlc_batched`. A new test that needs
`erlc`/`erl` calls one of those; it never prints "skipping" on its own. CI sets
`BEAMTALK_REQUIRE_ERLANG: "1"` in `ci.yml` and `corpus.yml`.

**Why this matters:** Assertions on one function cannot see an `erlc` rejection elsewhere in the module. These tests catch syntax errors that targeted assertions miss.

---

### 4. Stdlib Tests (Bootstrap Expression Tests)

Expression tests for bootstrap-critical primitives that TestCase transitively depends on. These must remain as expression tests because TestCase itself relies on these features working correctly.

**Location:** `stdlib/bootstrap-test/*.btscript`

**Count:** 13 test files (`find stdlib/bootstrap-test -name '*.btscript' | wc -l`)

**Command:** `just test-stdlib`

**How it works:** The `beamtalk test-stdlib` command compiles each `.bt` file, parses `// =>` assertion comments, generates a thin EUnit wrapper, and runs via `eunit:test/1`. No REPL or workspace is involved — tests compile and execute directly on BEAM.

**Which assertion goes where:** `// =>` asserts in expression tests (`.btscript` files) and doc
examples. In a `TestCase` method (BUnit, `test/*.bt`) it is an ordinary comment that asserts
nothing, so the compiler warns about it; use `self assert: actual equals: expected` and friends.

**Test file format** (same `// =>` format as E2E):
```beamtalk
// Basic arithmetic
1 + 2
// => 3

5 negated
// => -5

// String operations
"hello" size
// => 5
```

**An expression without `// =>` isn't run.** `just test-stdlib` and `just test-repl-protocol` fail and name the line. Give every
expression one, also those before the line that you want to check:
```beamtalk
x := 0
// => _
3 timesRepeat: [x := x + 1]
// => nil
x
// => 3
```

**With fixtures** (`@load` directive, used in bootstrap tests only):
```beamtalk
// @load test/fixtures/counter.bt
// (path is CWD-relative; `just test-stdlib` runs from `stdlib/`, so this is stdlib/test/fixtures/counter.bt.)

Counter spawn
// => _

// Wildcard _ means "runs but don't check result"
```

**Bootstrap files (DO NOT migrate to BUnit):**
`arithmetic.btscript`, `blocks.btscript`, `booleans.btscript`, `bt1226_metamorphic.btscript`, `equality.btscript`, `erlang_exceptions.btscript`, `errors.btscript`, `exceptions.btscript`, `float.btscript`, `literals.btscript`, `string_methods.btscript`, `symbol.btscript`, `type_pattern_class_hierarchy.btscript`

**When to use stdlib expression tests:**
| Test needs... | Use stdlib test? |
|---|---|
| Bootstrap-critical primitives (arithmetic, strings, booleans) | ✅ Yes |
| Tests that TestCase depends on transitively | ✅ Yes |
| Tests that fail static type checks in BUnit (e.g. `Number subclasses`) | ✅ Yes |
| All other language feature tests | ❌ No — use BUnit tests |

**Adding a new stdlib test:**
1. Create `stdlib/bootstrap-test/my_feature.btscript`
2. Add expressions with `// => expected_result` annotations
3. Run `just test-stdlib`

**Design:** See [ADR 0014](../ADR/0014-beamtalk-test-framework.md) for the full rationale behind compiled expression tests vs E2E tests.

---

### 4b. BUnit Tests (TestCase Classes)

SUnit-style test classes that subclass `TestCase`. The primary home for language feature tests — collections, closures, regex, actors, reflection, and more.

**Location:** `stdlib/test/*.bt` (project test directory)

**Count:** grows continuously (hundreds of files) — get the current total with:
```bash
find stdlib/test -maxdepth 1 -name '*.bt' | wc -l
```

**Command:** `just test-bunit` or `beamtalk test`

**How it works:** The `beamtalk test` command first pre-compiles all `.bt` files in the `fixtures/` subdirectory, making fixture classes available on the BEAM code path — similar to how all classes exist in a Smalltalk image. It then discovers `.bt` files containing `TestCase subclass:` definitions, compiles them through the normal pipeline, generates EUnit wrapper modules, and runs all test methods. Each test method starting with `test` is auto-discovered and run with a fresh instance. **Limitation:** currently only the first `TestCase` subclass in each `.bt` file is compiled (a warning is emitted if more are found), so put each test class in its own file.

**No workspace under `beamtalk test`:** the class-side facades (ADR 0129) are ordinary classes, so `Beamtalk`, `Transcript show:` (which falls back to Logger) and `SystemNavigation` work in BUnit. `Workspace` has no live workspace behind it there: `Workspace isAvailable` answers `false` and every other `Workspace` selector raises `no_workspace`. BUnit therefore checks `Workspace` selectors by reflection (`Workspace class includesSelector: #load:`); live behaviour belongs in `tests/repl-protocol/cases/*.btscript` (see `stdlib/test/workspace_test.bt`).

**Test fixtures:** Place fixture classes in `stdlib/test/fixtures/`. All `.bt` files in this directory are automatically compiled and made available to all test files — no explicit loading needed. Just use the class name directly in your tests. The compiled fixtures are kept in `stdlib/test/_build/` between runs (BT-6869), so only the first run after a new compiler or a fresh checkout compiles all of them; later runs compile the fixtures that changed. A run of one file loads only the fixtures it needs, and all of them when its source doesn't settle that (BT-7209); the rule, with the words that count as asking the runtime, is in `crates/beamtalk-cli/src/commands/test/needed_fixtures.rs`. See [Incremental Compilation](../beamtalk-tooling.md#incremental-compilation) for how that is decided.

**Hazard — shared `Supervisor`/`DynamicSupervisor` fixtures:** `supervise` on a `Supervisor`/`DynamicSupervisor` subclass registers the running process under `{local, ClassName}` — one node-wide, name-registered singleton, not a per-test instance (`beamtalk_supervisor:startLink/1`). Since BUnit runs non-serial test classes concurrently, any two test classes that call `supervise`/`stop` on the *same* fixture class race: one test's teardown can `stop` the shared supervisor (and its children) out from under another test still using it, producing spurious "actor process has terminated" failures (BT-2729, BT-3379). If a test class touches a shared `Supervisor`/`DynamicSupervisor` fixture, declare `class serial -> Boolean => true` on it (see `SupervisorWhichTest` or `DynamicSupervisorDefaultsTest`) so it never runs concurrently with another class sharing that fixture.

**Test file format:**
```beamtalk
// stdlib/test/counter_test.bt
// Counter class is available from stdlib/test/fixtures/counter.bt — no @load needed

TestCase subclass: CounterTest

  testInitialValue =>
    self assert: (Counter spawn getValue) equals: 0

  testIncrement =>
    self assert: (Counter spawn increment) equals: 1

  testMultipleIncrements =>
    | counter |
    counter := Counter spawn.
    3 timesRepeat: [counter increment].
    self assert: (counter getValue) equals: 3
```

**Lifecycle:** For each test method: create fresh instance → `setUp` → test method → `tearDown`

**Assertion methods:**

| Method | Description | Example |
|--------|-------------|---------|
| `assert:` | Assert condition is true | `self assert: (x > 0)` |
| `assert:equals:` | Assert two values equal | `self assert: result equals: 42` |
| `deny:` | Assert condition is false | `self deny: list isEmpty` |
| `should:raise:` | Assert block raises error | `self should: [1 / 0] raise: #badarith` |
| `waitUntil:`, `waitUntil:timeout:` | Wait until block answers `true` | `self waitUntil: [store isLoaded] timeout: 500` |
| `fail:` | Unconditional failure | `self fail: "not implemented"` |

**REPL integration:** TestCase classes can also be run interactively:
```text
> Workspace load: "stdlib/test/counter_test.bt"
> CounterTest runAll        // Run all tests in class
> CounterTest run: #testIncrement  // Run single test
```

**When to use BUnit tests:**
| Test needs... | Use BUnit? |
|---|---|
| Language features (collections, closures, regex, etc.) | ✅ Yes |
| Stateful test setup/teardown | ✅ Yes |
| Multiple assertions per test | ✅ Yes |
| Testing complex actor interactions | ✅ Yes |
| Bootstrap-critical primitives | ❌ No — use stdlib tests |
| REPL command testing | ❌ No — use E2E |

**Adding a BUnit test:**
1. Create `stdlib/test/my_feature_test.bt` with `TestCase subclass: MyFeatureTest`
2. Add test methods prefixed with `test`
3. Run `just test-bunit`

**File and class names:** a package `.bt` file compiles to the BEAM module `bt@<package>@<path>`, where `<path>` is the snake-cased path under the source root without `.bt` (`src/http/server.bt` becomes `http@server`; ADR 0026). The mapping loses case, so `FooBar.bt` and `foo_bar.bt` in one package both become `bt@<package>@foo_bar`. A build that finds two files deriving the same module fails up front and names both files and the module (BT-5074). Test class names must also be unique in scope: `beamtalk test` stops on a duplicate test class name (BT-4350). Name the file after the class in snake case (`MyFeatureTest` in `my_feature_test.bt`).

**Design:** See [ADR 0014](../ADR/0014-beamtalk-test-framework.md) Phase 2 for the full TestCase framework rationale.

---

### 4c. BUnit Property Tests (ADR 0163)

A property test states a law and lets the engine look for a value that breaks it. It is an
ordinary BUnit test method that calls `forAll:check:` on `TestCase`, so it lives in
`stdlib/test/*.bt` (or a library's `test/`) and runs under `just test-bunit` and `beamtalk test`.
The decision and its alternatives are in [ADR 0163](../ADR/0163-property-based-testing-in-bunit.md);
the language-level reference with runnable examples is
[TestCase: property tests](../guide-tests-and-warnings.md#property-tests).

**Writing one.** Build an `Arbitrary` with one of its class-side constructors, then check a law over its values:

```beamtalk
TestCase subclass: ReverseTest
  class propertyCases -> Dictionary => #{#testReverseTwice => 200}

  testReverseTwice =>
    self forAll: (Arbitrary listOf: Arbitrary integer) check: [:xs | xs reversed reversed =:= xs]
```

A case fails when the block raises (a failed `assert:`, a `does_not_understand`, any error) or answers
`false`; any other answer passes. `self assume: cond` discards a case instead of failing it (a
filter or `assume:` that discards more than 10 cases per accepted case fails the test, naming
which). `forAll:and:check:` takes two Arbitraries; use `Arbitrary tuple:` for more. The case count is 100,
or the selector's entry in `class propertyCases`; `class propertyCaseLimits` (default 1,000 ms) is
the per-case deadline, so a hang fails at its case with a token instead of at the test timeout.

**Seeds: fixed on a pull request, random in the soak.** Case *i* of a property comes from a seed
derived from the run's base seed (0 by default), the class, the selector, the ordinal of the
`forAll:` call in the method and *i*. So a pull request runs the same cases every time, and a red
property is the change's fault; a new test, a reordered class or `run:` of one test shifts no other
test's cases. (Renaming a class or selector, or inserting a `forAll:` before another in the same method,
does change its cases.) To explore, pass the options of [`beamtalk test`](../beamtalk-tooling.md#parallel-test-runner):

```bash
beamtalk test --property-seed random              # prints "property base seed: N" first
beamtalk test --property-seed random --property-cases 10000 --property-timeout-cap 300   # a soak
```

`BEAMTALK_PROPERTY_SEED` and `BEAMTALK_PROPERTY_CASES` are the same options as variables. The REPL
protocol's `test` op and MCP's `test` tool take `propertySeed`, `propertyCases` and `propertyReplay`.
The LiveView Tests page has no control and runs the defaults. A property is one test under the 0.5 s
budget and the 30 s timeout, so at 100 cases a case has about 5 ms; lower `propertyCases` or make the
cases cheaper before raising a timeout. The engine stops by case count, never by time.

**The nightly soak.** The `nightly.yml` job `properties-soak` (ADR 0163 phase 4) runs the same
properties with `--property-seed random --property-cases 10000 --property-timeout-cap 300`
(`just test-properties-soak`; § [5a. Model tests](#5a-model-tests-adr-0162-bt-6423) says how it is wired and triaged).
Run that command by hand to explore locally. The soak is not coverage-guided and does not replace
`cargo-fuzz`.

**Reading a failure and replaying it.**

```text
FAIL ListLawsTest testReverseOnce: property falsified at case 1 of 100 (base seed 0); shrunk in 15 steps to:
    #(0, 1)
  failure: the block answered false
  replay: beamtalk test --property-replay "ListLawsTest>>testReverseOnce#1=p1.AQAAAQABAAA"
```

The first line names the test, the case that failed and the base seed; the value is the *shrunk* argument as
`printString` shows it (both arguments for `forAll:and:check:`); `failure:` is the message of the
smallest failing case. Shrinking accepts an edit only if it fails the *same* way (same outcome kind,
same error kind, same raising method), so a leaked name that now fails differently is not "shrunk to".
It stops at 20,000 evaluations, 10 s, or the test's remaining time less 1 s, and then says so and
prints the smallest value found so far. If a test is killed at its deadline, the failure names the
last case, failure or shrink it reached, with its token. Replay the token with
`beamtalk test --property-replay TOKEN`, in the REPL with
`MyTest run: #testSelector replay: TOKEN`, or as `propertyReplay` on the `test` op; it runs that one
case once and no other test. A token depends on the generator's code, so it is a way to reproduce, not
something to keep.

**From counterexample to example test.** Before the fix merges, write the shrunk value as a literal
example test in the same class (not the token, which changes when the generator does). The fix's pull
request shows that example failing before the fix. Never change the pull-request seed to make room for
a fix. A soak failure is replayed from its token and classified as in
[ADR 0162](../ADR/0162-model-based-and-fault-injection-tests-for-the-concurrent-cores.md) decision 6:
runtime bug, contract gap, contract undecided or model bug (the model here is the property).

**State: `setUp` runs once, a property resets its own.** `setUp` and `tearDown` run once per property
*test*, not once per case. A property whose cases change shared state (an actor made in `setUp`, a
registered name, a table, a file) must reset it at the start of each case, inside the block;
otherwise a case's result depends on the cases before it, and neither shrinking nor replay is sound.
The simplest fix is to build what a case needs inside the block. Each evaluation runs in a fresh worker
process that is killed when it ends, which cleans up linked processes, ports and its process
dictionary. `forAll:check:ensure:` handles what a kill does not reach: an unlinked actor
(`spawn`), a registered name, a file or a row in a shared table. Its third block runs after every
evaluation (pass, fail, timeout, discard, and each shrink), in the test process, with the generated
value. A failure in `ensure:` fails the test and stops shrinking.

**Stateful properties: a command list, no state-machine API.** To test something with state, generate a
list of commands as tagged tuples and fold it through the system and a model, asserting each reply
against the model's together with the step number. A command allowed only in some states is drawn in
the model's state, by a generator that threads the model through `bind:`; shrinking replays that
generator, so a shrunk program stays valid. One model step method serves the generator and the check.
An actor made in a case is stopped in an `ensure:` inside the check block, because `spawn` is unlinked
and the worker's kill does not reach it. The worked example is
[Stateful Properties](../guide-tests-and-warnings.md#lists-of-commands); why there is no
`proper_statem`-style API, and what would change that, is ADR 0163 decision 4. Parallel,
linearizability-checked properties stay with the PropEr models of §5a.

**Where domain generators live.** `Arbitrary` and the engine are in the stdlib and cover the stdlib's own
value classes. Generators for a library's types (HPACK headers, YAML documents, HTTP requests) are
built from them in that library's `test/` folder (for example a sealed `HPACKGen` class), not in the
stdlib; several libraries that need the same ones can later share a package.

**How it compares with the repository's other property and fuzz tools:**

| | `proptest` (Rust) | `cargo-fuzz` (Rust) | PropEr models (ADR 0162, §5a) | BUnit properties |
|---|---|---|---|---|
| Tests | Compiler internals: parser, unparse, codegen structure | The compiler binary, for crashes, on raw bytes | The runtime's two concurrent cores, with parallel and fault commands | Beamtalk code: the stdlib and libraries, as a user sees it |
| Inputs | Rust strategies over Rust types | Bytes, coverage-guided | Erlang command lists | Beamtalk values, typed generators |
| Pull request | 512 cases, fresh random seed each run | Not run | 100 sequential cases, fixed seeds | Default 100, fixed seeds |
| Nightly | 10,000 cases | 5 minutes per target | 20,000 cases, random seed, printed | 10,000 cases, random seed, printed (`properties-soak`) |
| Unit of reproduction | Seed or regression file | Crash artifact | Saved counterexample term | Replay token, then the example test |

BUnit properties add the language-level law, such as a round-trip, in the same terms and on the same
values a library's user writes. They replace none of the other three.

### 5. Erlang Runtime Unit Tests

EUnit tests for the Erlang runtime modules.

**Location:** `runtime/apps/beamtalk_runtime/test/`

| Test File | Tests |
|-----------|-------|
| `beamtalk_actor_tests.erl` | Actor lifecycle, message dispatch, doesNotUnderstand |
| `beamtalk_hot_reload_tests.erl` | Hot code reload, state migration |
| `beamtalk_codegen_simulation_tests.erl` | Codegen round-trip via EUnit simulation |

**Running:**
```bash
just test-runtime                              # every suite (what CI runs)
cd runtime && rebar3 eunit --module=beamtalk_actor_tests   # one suite
# a two-node suite (beamtalk_dist_*, beamtalk_node_tests, ...) needs a private epmd:
cd runtime && ERL_EPMD_PORT=4373 rebar3 eunit --module=beamtalk_dist_wire_tests
```

**Two-node suites use a private epmd (BT-5729).** `beamtalk_dist_test_helper`
refuses to make the test node distributed on the host's shared epmd port
(4369), so a test run neither registers in nor depends on the epmd every other
Erlang node uses. `just test-runtime`, `just coverage-runtime` and `just
test-isolation` set `ERL_EPMD_PORT` (default 4373, `BEAMTALK_TEST_EPMD_PORT`
picks another); set it yourself when running one of those suites directly.

**Every suite runs — the test set is generated (BT-3896).** `just test-runtime`,
`just coverage-runtime` and CI (as node groups or in one node, see below) all
use the `eunit_tests` list of a bare `rebar3 eunit` (no `--app`), that `runtime/rebar.config.script` builds at
config-load time for `beamtalk_runtime`, `beamtalk_workspace` and
`beamtalk_compiler`:

- `{application, App}` for each app — every source module plus its
  `Module_tests` companion (wherever in the three apps' `test/` dirs it lives);
- `{module, M}` for every other module in those `test/` dirs that defines a
  zero-arity `*_test`/`*_test_` function (EUnit's own discovery rule), so a
  standalone suite such as `beamtalk_dist_wire_tests` or a companion of a
  `beamtalk_stdlib` source module (`beamtalk_tuple_tests`) is picked up with
  no registration step. Fixtures and helpers define no tests and are left out.

Do not pass `--app=...` in a recipe or workflow: EUnit's `{application, App}`
spec alone never reaches a test-dir module with no `src/` counterpart, which
is how ~50 suites were silently skipped before BT-3896. The same holds for
`beamtalk_stdlib`, which has no place in that list: run its suites with
`rebar3 eunit --dir=apps/beamtalk_stdlib/test`, the set CI runs. `--app=beamtalk_stdlib`
leaves out those with no `src/` counterpart (BT-6872). Do not wire a suite
into another via `{module, ...}` generators either — it runs on its own.

All of these suites share **one VM**, standalone suites after the companions.
A fixture must start (and load) what it needs itself — the runtime app, the
stdlib classes (`beamtalk_stdlib:init/0`), the `telemetry` module, a
workspace capability (`beamtalk_capability:set/1`) — rather than rely on an
earlier suite having done so, and must not assume a registry it shares with
other suites (live actors, classes) is empty.

The only way to leave a suite out of the default run is the `EunitExcluded`
list in `runtime/rebar.config.script`, one `{Module, "reason"}` entry each.
Entries without a reason, or for a module that no longer exists or is now
reached as a companion, fail the config load. An entry is a known-red suite
waiting on a fix (its reason names the failing tests); delete the entry in the
PR that fixes it.

**Example** (`beamtalk_actor_tests.erl`):
```erlang
sync_message_with_reply_test() ->
    {ok, Counter} = test_counter:start_link(10),
    ?assertEqual(10, gen_server:call(Counter, {getValue, []})),
    gen_server:stop(Counter).
```

**Test fixtures:** `test_counter.erl`, `test_throwing_actor.erl`, etc.

---

#### Test-order isolation (BT-4934)

`just test-runtime` runs the EUnit modules in one fixed order in each of its
nodes (and `just test-runtime-one-node` in a single one), so a module that relies on state another module left behind (a registered class, a
running `beamtalk_announcements`, a started app, an atom another module already
created) passes there and fails alone. `just test-isolation <mode>` runs the
suites in the orders that expose this, prints a table (module, tests,
failures, time) and exits non-zero on any failure:

| Mode | What it runs |
|------|--------------|
| `alone` | every module in its own fresh `erl` node, 4 at a time (`--jobs N`) |
| `reverse` | the whole suite in reverse module order |
| `random` | the whole suite in a shuffled order; the seed is printed, `--seed S` reproduces it |
| `forward` | the whole suite in sorted order (a control for the other two) |
| `groups` | the whole suite as N fresh nodes at once (BT-6078, below) |
| `culprit M` | runs `[X, M]` in a fresh node for every other module X and lists the X after which `M` fails: who leaves state behind |

`--only M1,M2` narrows a mode to named modules, `--part runtime|stdlib` to one of
the two nodes (the runtime, workspace, compiler and test_support suites, or the
stdlib suites), and `--skip-prepare` reuses the existing `_build/test` (debugging
only). `--shard I/N` runs the modules `erlang:phash2(Module, N)` puts in shard I.

`reverse`, `random` and `forward` stop a node when no module finishes for 5 minutes
(`--module-limit SECONDS`). The report names that module and the last test it started, and lists
the modules after it as not reached. There is no limit for the whole node, only the job's 45
minutes: one of 900 s cut the suite off when it had grown past it (BT-7091). A node in
the other modes has a limit as a whole (15 minutes, for node groups 12 to 30). The limit of a single test is EUnit's (§ Test timeouts).

The check runs nightly only (owner decision 2026-12-23), through the composite action
`.github/actions/beam-suite-order`:

- **Nightly: `alone`, `reverse`, `random` on the whole suite** (`nightly.yml`, job
  `eunit-isolation`, one leg per mode), plus the whole suite in one node (job
  `eunit-one-node`, below). `forward` and `culprit` are for local debugging.
- **Not on a pull request, and not on a push to `main`.** From BT-6051 until 2026-12-23 a pull request that
  changed Erlang ran `reverse` on the part it touched, at the end in two shards. The nightly's `reverse`
  runs the whole suite in one order, so it covers every pair of modules those jobs did and more. The price is
  time: an order dependency shows in the next Nightly instead of before the merge. The Nightly is red then,
  and `ci-triage.yml` files the issue. Before you merge a change to test setup or teardown, run
  `just test-isolation reverse` (`--part` narrows it).

When a run fails, the log ends with `===== reproduce locally =====`: the command
that reruns the same order (`just test-isolation reverse --part P`, or `random
--seed S`) and, for each failed module, `just test-isolation alone --only M` and
`just test-isolation culprit M`, which names the module that leaves state behind.
`alone`, `reverse` and `random` are all blocking: a failure fails the Nightly run
and is triaged like any other main-red. `random` uses a new seed every night. It
became blocking in BT-4962, after 30 fresh seeds in a row were clean on `main`.
`eunit-one-node` is blocking too. None of the four gates `publish-nightly`.
`alone` also fails a module that leaves a bare-started `beamtalk_*` server behind.
`reverse`, `random`, `forward` and `groups` fail a module that leaves actors running, and print
`LEAK after M:` with their classes (BT-7331): stop them in the test's teardown, with
`beamtalk_test_proc:stop/1`. `just test-isolation forward --only M` shows it for one module.
They also print `CLASS MODULES left by M:` for a module after which more class modules without a class are
loaded (BT-7498). It fails nothing, but each one makes later suites slower: `beamtalk_test_class:remove_since/1` or
`unload_unused/0` in the teardown unloads them.
Reproduce a failing seed with `just test-isolation random --seed S`, list its
order with `--print-order`, and shrink it with `forward --order <modules>`
(`--order` runs exactly those modules, in that order, in one node) or
`culprit <module>`.

##### Node groups (BT-6078, ADR 0159 decision 3)

`just test-runtime` runs the whole suite as N fresh `erl` nodes at once on one machine, on
every platform and in the CI jobs `test-runtime` and `otp-window-runtime` (BT-6084).
`just test-isolation groups` is the same run with options. `rebar3` starts once, to compile the test build. N is the number of
cores, on Windows one fewer (`--groups N` or `EUNIT_ISOLATION_GROUPS` overrides it). A module goes to
group `erlang:phash2(ModuleName, N)`: there is no timing file, and adding a module
does not move any other. `--group I` runs only group I of N.

- **The module set** is the one `runtime/rebar.config.script` computes for
  `rebar3 eunit` (`eunit_tests`, `EunitApps`, `EunitExcluded`) plus the stdlib test
  suites of `rebar3 eunit --dir=apps/beamtalk_stdlib/test`. The script exposes it as
  `beamtalk_eunit_modules`; `eunit-isolation.escript` reads it and has no discovery
  of its own, so every mode (`alone`, `reverse`, `random`, `forward`, `groups`) runs
  the same modules. `--only` takes a suite or its `M_tests` companion.
- **Each node has its own working directory**, `runtime/_build/isolation/group_I/cwd`,
  for the files the test `sys.config` writes by relative path
  (`beamtalk_test_warnings.log`). Its whole output is `group_I/node.log`. CI uploads both
  on failure.
- **A failure** prints the group, the module, `just test-isolation groups --groups N
  --group I` to rerun the group, `just test-isolation alone --only M` for the module and
  `just test-runtime-one-node` for the suite in one node.
- **One node, nightly:** `just test-runtime-one-node` runs the suite as `rebar3 eunit` does
  (the runtime, workspace and compiler suites in one node, then the stdlib ones in a second).
  The nightly `eunit-one-node` job runs it with `--check-groups`: the node groups run after
  it, and the multiset of `<testcase name>` of both must be the same. A different count or
  name fails the run and lists the first 20 on each side, so a test's title must not hold a
  unique name or a node name.
- **Under cover:** `just coverage-runtime` uses the groups too (BT-7231). `groups --cover DIR`
  instruments in every node the modules `rebar3 eunit --cover` does, and each node writes
  `DIR/eunit_group_I.coverdata`; the recipe merges them.
- **What keeps one node:** `test-runtime-paths` (a few modules). It reads the same module set.
- **Going back:** make `one_node` in `cmd_runtime` (`scripts/ci/just_recipes.py`) always true.

Measured on the same CI runner, in the nightly shadow runs before the switch: 647 s in one node
and 211 s in node groups (2026-12-22), 1234 s and 341 s (2026-12-23). The first of each pair
includes compiling the test build and both `rebar3` starts, the second neither.

A test must set up and tear down what it needs and assert its own
preconditions; never skip or quarantine a test to make this check pass. The
shared helpers:

- `beamtalk_test_boot:start_app/1`: asserts an application start, stops a
  bare-started child (`beamtalk_xref`, `beamtalk_alias_xref`, ...) that blocks
  the supervised start, and restarts the runtime when an earlier suite left it
  without the bootstrap `Object` class. Never ignore the result of
  `application:ensure_all_started` in a test.
- `beamtalk_test_boot:boot_real_stdlib/1`: the stdlib classes a test uses. It
  heals the state where stdlib modules are loaded but their classes are gone
  (`beamtalk_stdlib:init/0` skips loaded modules).
- `beamtalk_test_boot:no_compiler/0` for tests of the no-compiler error paths;
  `beamtalk_test_boot:compiler/0` for tests that need it.
- `beamtalk_test_boot:ensure_server/1,2,3` starts a named server (`Name:start_link`) when
  it is not running and returns `{started, Pid}` or `{running, Pid}`;
  `beamtalk_test_boot:stop_server/1` stops only what the test started. Never hand-write
  `case whereis(X) of undefined -> {ok, _} = X:start_link(); _ -> ok end`.
  `beamtalk_test_boot:telemetry/0` starts `telemetry` and `telemetry_poller`;
  `beamtalk_test_boot:skip_if_runtime_supervised/2` is the guard for a test that needs
  exclusive control of a server the live runtime supervises.
- Do not reach into runtime internals from a test: `sys:replace_state`, or
  `ets:insert/delete` on a runtime-owned table (listed in
  `scripts/ci/runtime-owned-ets-tables.txt`). `just lint-test-hygiene` enforces this, the
  `ensure_server` rule and the `%% sleep:` note rule below; existing sites are counted in
  `scripts/ci/test-hygiene-allowlist.txt`, which only shrinks.
- **Say why a test reaches into runtime internals (BT-6140).** Every `sys:get_state` /
  `sys:replace_state`, `ets:insert` / `ets:lookup` / `ets:delete` on a runtime-owned table,
  and process-dictionary access (`put` / `get` / `erase` of a key the runtime also uses,
  or `process_info(Pid, dictionary)`) in `runtime/apps/*/test` and
  `beamtalk_test_support/src` is one of: a sync barrier, written
  `beamtalk_test_wait:sync/1` (never a bare `_ = sys:get_state(Pid)`); a call to the public
  API or a `beamtalk_test_support` helper; or white-box on purpose, marked with
  `%% White-box: <what representation it pins>` on the line, in the comment block directly
  above it, or anywhere in the enclosing function (one comment above a helper or a
  generator covers its sites). A bare mention of "white-box" without `White-box:` and a
  reason does not count. `just lint-test-hygiene` fails on an unmarked site, naming the
  file, line and these forms, and runs its self-test first (`escript
  scripts/ci/lint-test-hygiene.escript --self-test` runs only that). No allowlist.
- **Waiting (ADR 0159 decision 4).** `beamtalk_test_wait` is the one way a test waits:
  `until/1,2,3` and `value/2` for a condition, `sync/1` for a process to drain its
  mailbox, `dead/1,2` for a process to die, `class/1,2` for a class to register. Extend
  it rather than adding a helper. To prove that something does **not** happen, wait a
  short fixed time and say so: a `timer:sleep/1`, or a `receive ... after N -> ok` that
  is only a wait, needs a `%% sleep: <why>` note on its line or in the comment block
  directly above. `just lint-test-hygiene` fails on one without it; sites that
  predated the rule were counted per file as `sleep` in
  `scripts/ci/test-hygiene-allowlist.txt`, which only shrinks (it holds no `sleep`
  entries today, so every such site needs the note). A `receive` that waits for
  a message and raises on timeout is not a sleep.
- **Testing a timeout path.** Never wait out a production default (5 s or more of real
  time per test). Pass a short timeout into the code under test, with a slow stand-in that
  outlasts it. Where the code takes it as an argument, pass it (`resolve_completion_type/2`,
  `trigger_code_change/4` with `#{change_wait_ms => N}`). Where the timeout is deep in the
  runtime, it reads an application variable that defaults to the production value
  (`initialize_timeout_ms`, `remote_call_timeout_ms`, ...), and the test sets it for the
  call under test with `beamtalk_test_boot:with_app_env/4`, which restores it. Do not add
  an `application:get_env` to a per-message path (a plain sync send) for this; the spawn
  and remote-call paths above do one per call, which their own cost dwarfs. A converted test must still check the
  same outcome and fail when the timeout path is broken.
- `beamtalk_test_class:ensure_fixture_loaded/2` (replaces a stray class of the
  same name), `with_class/2`, `snapshot_instances/1` + `stop_instances_since/1`
  (stop actors a suite spawned through the evaluator), `beamtalk_test_proc`.

#### The constructor sweep (ADR 0167 §4)

`beamtalk_constructor_sweep` (in `beamtalk_test_support`) runs every class-side constructor (`new`, `new:`, `startLink`, `startLink:`), each in a fresh process, and fails when one leaves that process with a link, a port, a monitor or an ETS table. The process that a `startLink` answers may be linked. The failure names the class and selector. It reads the constructors from what the classes published, so a new one is swept without a change. `beamtalk_constructor_sweep_tests` sweeps the stdlib (`just test-runtime`), and `just test-examples` sweeps each example package after its tests.

- **`{left, ...}`**: the constructor creates something tied to its process, which ends with whoever sends the constructor. Create it in an actor or in a process of the runtime.
- **`no_arguments`**: the constructor takes an argument the sweep does not know. Add a representative one to `arguments/2`; it is never skipped.

User code is covered by the development check that codegen adds to constructors in a build without `--optimize` (`beamtalk_constructor_check`; tests: `beamtalk_constructor_check_tests`).

### 5a. Model tests (ADR 0162, BT-6423)

A model test generates a list of commands from a state machine, runs it against the real
runtime, and checks a postcondition after each command ([ADR 0162](../ADR/0162-model-based-and-fault-injection-tests-for-the-concurrent-cores.md)).
It is PropEr's `proper_statem`, called from ordinary EUnit tests. The shared helper is
`runtime/apps/beamtalk_test_support/test/beamtalk_test_model.erl`. PropEr is in the `test`
profile of `runtime/rebar.config` only, with an exact version. **Only `beamtalk_test_model` (and the
helper's own self-test) references PropEr**: it is GPL-3.0-or-later, and the licence
exception in `architecture-principles.md` rests on that. A model module exports the plain
`proper_statem` callbacks and builds its generators with `beamtalk_test_model:oneof/1`,
`elements/1`, `call/3` and the other wrappers. It includes no PropEr header.

- **Pull request: `beamtalk_test_model:check(sequential, ?MODULE)`.** Case `i` is generated from its
  own fixed seed with `proper_gen:pick/3`, so a change to one case shifts no other. A failing case is
  written to disk before shrinking starts, then shrunk with a small `max_shrinks`. It skips, and says
  so, unless the model exports `pull_request_enabled/0` returning `true`; the class models
  do (BT-6426, BT-6614), the edit executor's runs in the nightly only (BT-7198). An optional `reset/0` runs before every case.
- **Nightly: `beamtalk_test_model:soak(?MODULE, Setup, Teardown)`.** Empty unless `BT_MODEL_CASES` is
  set. Then it prints a random seed (`BT_MODEL_SEED=A,B,C` pins one) and runs the sequential and the
  parallel property. `just test-models-soak` runs every `*_model_tests` module, one per fresh node
  through `eunit-isolation.escript alone`, with `BT_MODEL_CASES` (default 20000). The `nightly.yml`
  job `models-soak` calls it through `.github/actions/beam-suite-models-soak` on the newest OTP of
  the window, with a timeout on the soak step of its own. It has no `ci-table.toml` row. One
  `Setup` serves every case of a property, so nothing in it may grow with the case count: a
  `meck:new` in it passes `no_history` unless a test reads that history. A mock that kept its
  history made each case of the class registry model slower than the last (1.6 ms a case at the
  start, 9.7 ms after 8,000), and 20,000 cases outran the 900 s per-module limit (BT-6507).
  A model whose two properties need too long for one node gives each a module of its own with
  `soak/4`: `beamtalk_class_side_parallel_model_tests` holds only the parallel soak of
  `beamtalk_class_side_model_tests`, and `beamtalk_class_guard_parallel_model_tests` that of
  `beamtalk_class_guard_model_tests`. A model with slow cases exports `soak_divisor/0` and runs one case
  for `N` of another model's.
- **Edit soak (ADR 0162 decision 2d, BT-7208).** `just test-edits-soak` runs 100 new scenarios of the
  edit corpus and every kill of an edit's job ([below](#edits-of-the-live-image-the-corpus-and-the-kill-table)).
  It is a step of the same job `models-soak`, takes about 2 minutes and may take 5.
- **Property soak (ADR 0163 phase 4).** `just test-properties-soak` runs the BUnit properties of
  `stdlib/test` with `--property-seed random --property-cases 10000 --property-timeout-cap 300`.
  The seed is printed first; a failing property prints its name, case and replay token in the log
  (`beamtalk test --property-replay <token>`). The `nightly.yml` job `properties-soak` calls it
  through `.github/actions/beam-suite-properties-soak` on the newest OTP of the window, with a
  `timeout(1)` on the soak step of its own. `ci-triage.yml` triages it as "Nightly"; `fuzz.yml` is
  not used. It has no `ci-table.toml` row. N and S are tuned again after ten nights.
- **A hang fails as a counterexample** (BT-6489), never as a soak the step's timeout kills. Each soak
  case runs in a process of its own, and one still running after 60 s is killed and fails as
  `{case_timeout, Ms, Stacks}`, with the stacks of the case and its parallel branches. The first
  failing run is saved and printed before shrinking starts, and shrinking stops after 5 minutes with
  the smallest failing case found by then.
- **The parallel property checks real-time order** for a model that exports `real_time_order/0`
  returning `true` (the class registry model does; BT-6436). PropEr's own parallel check accepts any
  interleaving that satisfies the postconditions, ignoring that an operation which had returned
  before another was called must come first. `beamtalk_test_model:run_parallel/2,3` records a
  monotonic call time and return time per command and passes only if an interleaving explains the
  results and respects that order. A failure is `no_real_time_order` or `no_possible_interleaving`,
  and the saved counterexample holds the timestamps (`real_time`). The helper's self-test uses a
  register with a deliberately stale read that passes PropEr's plain check and fails this one.
- **A failure** prints the counterexample term in the log and saves it, in `file:consult/1` form
  (the commands, the seed, the case count, the real-time timestamps of a parallel failure), to `runtime/_build/test/model-failures/`; the nightly job
  uploads that directory. The counterexample is the unit of reproduction, not the seed.
- **The guard test** in `beamtalk_test_model_tests` checks that the same seeds generate the same command
  lists, and pins one generation, so a PropEr release that changes `pick/3` fails there and not in a model.
- `beamtalk_test_model` is the only reader of `BT_MODEL_CASES` and `BT_MODEL_SEED`. The replay tooling
  (a replay recipe and `beamtalk_test_model:replay/3`) is built when the first nightly counterexample needs it.

#### What a model is, and where each property runs

A model is three things: an abstract **state** small enough to read (for the class registry, a map
from class name to its selectors, plus the tables their constructors made), generated
**commands** that call the runtime's public functions by name, and a **postcondition** per command that says what the call may answer in the model's
state. `next_state/3` moves the model along; the runtime moves itself; the property fails when an
answer is not one the model allows.

| Property | Runs | What it costs |
|---|---|---|
| Sequential (`check(sequential, ?MODULE)`, 100 cases) | Every EUnit job: the pull request's `test-runtime`, the three nightly isolation orders, the OTP window and cover | The class registry model measured 0.48 s without cover and 0.69 s with it (BT-6426); under the 1 s gate. The class-side model runs 65 cases, 0.6 s without cover (BT-6614), and the class-guard model 64. A case of these two loads modules, which takes several times longer in a node that has the whole suite's modules loaded (one node, as in `test-runtime-one-node`), so `beamtalk_test_model:sequential_parts/3` divides the cases over tests with 5 s each (BT-7230). No ADR 0159 budget and no `eunit-timeout-allowlist.txt` line cover it |
| Parallel (two branches after a sequential prefix) | Nightly only, through `soak/3`, one model per fresh node. The parallel properties of the class-side and the class-guard model run through `soak/4` in modules of their own (`beamtalk_class_side_parallel_model_tests`, `beamtalk_class_guard_parallel_model_tests`), so that each soak has a node to itself. Never on a pull request (ADR 0162, decision 4) | `BT_MODEL_CASES` cases, 20000 by default, divided by the model's `soak_divisor/0`: 4000 for the class-guard model, whose cases load modules |

A sequential case fails every time or is not a counterexample. A parallel one fails with a
probability, so it is replayed before it is classified.

#### When a model fails

Don't repeat a failed model test until it happens to pass. Replay the saved counterexample (the file under
`_build/test/model-failures/` and the term in the log), then classify it. Decision 6 of the ADR has
the four kinds:

| Kind | Meaning | Action |
|---|---|---|
| Runtime bug | The answer contradicts the runtime's documented contract, or two of its answers contradict each other | Issue with the counterexample; example test (below); fix |
| Contract gap | The runtime did what its documentation says and the model expected more | Change the model's wrapper, citing the documentation |
| Contract undecided | The documentation does not say what the call answers in that state (label `needs-spec`) | Issue that asks the question; the maintainer's answer goes into the function's documentation; the generator excludes the sequence until then, with the issue linked at that line |
| Model bug | The model's state or postcondition is wrong | Change the model. No runtime change |

A counterexample that does not replay (0 of 200) is kept on an issue labelled as a model flake. Three
unclassified flakes on one property stop that property's nightly run until one is classified.
The replay tooling (`beamtalk_test_model:replay/3` and a replay recipe) is not built yet; it
arrives with the first nightly counterexample that needs it.

**A counterexample becomes an example test before its fix merges** (decision 5). A sequential one is
written out as the plain calls it shrank to. A parallel one is written as a deterministic test that
forces the interleaving, by parking a process at a named point or with
`beamtalk_test_wait:sync/1`; a replay loop is not a regression test, because it passes sometimes on
broken code. The fix's pull request shows that test failing before the fix. The pull-request seeds
are not changed to make room for a fix.

#### The concurrency contract: linearizability

The models check **linearizability**. Concurrent operations must answer as if each took effect
atomically at one moment between its call and its return, so that the results match some
sequential order. An answer that no order produces is a runtime bug. A choice between orders that
are each valid is a contract decision, not a bug: label it `needs-spec` and ask.

**Class registry contract.** On one node, every single-class operation (define, redefine, remove, lookup, and each reflection read) is linearizable: it appears to take effect at one instant between its call and its return, and an answer no sequential order of the concurrent operations could produce is a bug. The object is the class *name*, with its row and indexes together; a class object denotes whichever class holds that name now. An operation interrupted by a crash of the registrar takes effect entirely or not at all, and an operation that answers an error has had no effect. Compound operations retry at most once and then answer a typed error. Reads that span several classes (superclass walks) are linearizable per step and are not a snapshot of the hierarchy. Nothing is promised across nodes: each node's registry is its own, and a class reference from another node resolves by name locally.

A class exists exactly when it has a row (`beamtalk_class_registry:class_exists/1`, BT-6714); it
has no process. A read or send looks at the row only, and a send
to the old name of a class that is being renamed answers as before the rename or `class_not_found`.
While a rename is in progress a reader may find the class under both names, never under neither.
When the rename has answered, or the next registrar has finished one that was cut off, only the new
name is there.

**The registrar and constructors.** Every write of a class (define, redefine, rename,
document, remove) is one request to `beamtalk_class_registrar`, and a row is one insert, so no reader
sees a row that mixes two writes. A write that is in flight when the registrar dies answers `registrar_down`,
and the caller makes it again; the next registrar finishes a rename that was cut off. A constructor runs in the process that sends it, in every state that the class can be in. The registry model
(`beamtalk_class_registry_model_tests`) checks the operations against each other;
`beamtalk_class_registrar_tests` kills the registrar at the exact moments that matter.

**The class-side shortcuts.** Compiled code answers many class-side sends and `isKindOf:` without a
look-up, from keys that an earlier look-up left (ADR 0166). `beamtalk_class_side_model_tests` (BT-6614)
loads, reloads, builds, renames and removes three related classes in any order, installs and removes
class-side funs, and requires that no shortcut gives another answer than a walk over the class rows.
Its call sites are written out in Erlang, so a change to the guard that `class_send.rs`,
`class_reference.rs` or `intrinsics/object.rs` emits needs the same change in `site/3`,
`compile_variant/3` or `kind_site/2`. Tests of the generated code pin those guards
(`crates/beamtalk-codegen/src/core_erlang/tests/`: `dispatch.rs`, `constant_class_methods.rs`, `residual_dynamic_sends.rs`),
so such a change fails there first.

**The serialization points.** The runtime is atomic in three places only: the class registrar's
mailbox (a `gen_server` handles one call at a time), one `ets:insert/2` of a row and atomic name
registration (two processes cannot both register one name). Everything else is a sequence of steps that another process can
interleave with. A race comes from an operation that **spans two** serialization points: read the
row, then ask the registrar for a change (the class was removed between them). Each point alone is linearizable; the pair is not.

**Edit executor contract.** `beamtalk_workspace_edit_executor:run/2` runs edits one at a time, in the
order in which they were submitted. Two exceptions run beside the edit that waits for them: an edit
submitted within an edit runs inline, and one from a constructor that an edit waits for starts at
once. An edit whose submitter dies before it started never runs, one that started finishes also
when its submitter or the executor dies, and `{error, _}` means that nothing ran. If the executor dies, a submitter that waits gets an
error that does not say whether its edit ran, and the next executor waits for the edit that still
runs. `beamtalk_workspace_edit_executor_model_tests` (BT-7198, ADR 0162 decision 2c) checks this with
stub edits and kills of the submitters and the executor, in the nightly only. It has no journal, no
interrupts and no kills of a job: `beamtalk_workspace_edit_interleaving_tests` and
`beamtalk_workspace_install_job_tests` cover those.

#### Edits of the live image: the corpus and the kill table

Two tests run real edits, compiler included. They hold the rule that after any edit, finished,
interrupted or killed, the image, the stored source and the ChangeLog agree (ADR 0157; ADR 0162
decision 2d).

- **The corpus**, `beamtalk_workspace_edit_interleaving_tests`: four submitters race scripts of saves,
  removals, loads, protocol installs, a rename, class removals and registrations, and about one edit
  in four is interrupted before or after its commit claim. The scripts are a pure function of the
  seed; the interleaving is not. Every EUnit job runs seeds 1 to 8. The nightly runs 100 that no
  night ran before, from a number made from the date. The log names them first, and a failure prints
  its seed and the command that repeats it:
  `BT_CORPUS_SEED=N just test-isolation alone --only beamtalk_workspace_edit_interleaving_tests`.
  Repeat it several times before you call it fixed, since the scheduler decides the rest.
- **The kill table** in `beamtalk_repl_loader_tests`: each kind of edit, with its job killed at each
  state the install journal can be left in. It is deterministic. Every EUnit job runs a method save
  and a class removal at every step and each other kind at three; `BT_KILL_TABLE=all`, which the
  nightly sets, runs all. A new kind of edit gets a `kill_case/2` clause.

A failure is classified as [above](#when-a-model-fails), never re-run until it is green.
Not covered: a job killed between two classes of an edit that changes several (a rename, a method
rename, a protocol reload with users). `beamtalk_workspace_install_journal` says what is left then.

The house fixes, one per shape:

- **Retry once.** When the second step finds the first step's result gone, run the whole
  operation again a single time, then answer a typed error, never a raw exit. For example
  `beamtalk_class_registrar:remove/1` when the registrar dies under the removal. A wrapper in a test
  may retry only where the contract says the caller is expected to, and cites it.
- **Resolve by name at the point of use.** Do not hold a pid across a step. Take the name, and
  resolve it where the call is made. For example `canUnderstand:` from a name (BT-6431), and a read through a class
  object after the class was defined again (BT-6432).

**What the tests check, and what they do not.** PropEr's parallel check
(`run_parallel_commands/2`) passes when *some* interleaving that keeps each branch's own order
satisfies the model. That is serializability of the branches. It does not look at real-time order
between branches, so on its own it is weaker than the contract: a history passes even if an
operation that had returned before another was called only makes sense in the opposite order. A
model that exports `real_time_order/0` returning `true` adds that check
(`beamtalk_test_model:run_parallel/2,3`, BT-6436), and the class registry and edit executor models do. The check
is sound and incomplete: the recorded call and return times are wider than the true interval, so it
can miss a violation and cannot invent one. The sequential property checks one point per answer
(each answer is what the model says at the one instant of the call). Nothing checks a
superclass walk as one snapshot, because the contract does not promise one.

### 6. Integration Tests

There is no separate compiler daemon and no `*_integration_tests.erl` suite. The compiler runs in-process for batch commands and as an OTP Port (`beamtalk_compiler_server`) inside a workspace, so Rust/Erlang integration is covered by the suites above: the compiler-port EUnit tests under `runtime/apps/beamtalk_compiler/test/`, the REPL protocol tests (section 8) and the parity tests under `tests/parity/`.

---

### 7. Codegen Simulation Tests

Tests runtime behavior using **real compiled Beamtalk code** and simulated patterns.

**Location:** `runtime/apps/beamtalk_runtime/test/beamtalk_codegen_simulation_tests.erl`

**What they test:**
- `spawn/0` and `spawn/1` tests use **real compiled `counter.bt`** (unified E2E fixture - BT-239)
  - Validates actual `#beamtalk_object{}` record generation
  - Tests `'bt@counter':spawn()` from compiled module
- Other tests use simulated state for complex scenarios
- Method invocation (sync and async)
- State initialization and mutation
- Interaction between multiple actors

**Test Fixtures:** Compiled automatically by rebar3 pre-hook
- Source: `tests/repl-protocol/fixtures/counter.bt` (canonical implementation - BT-239)
- Compiled by: `runtime/apps/beamtalk_runtime/test_fixtures/compile_fixtures.escript` (runs automatically)
- Output: `bt@counter.beam` in `runtime/_build/*/lib/beamtalk_runtime/test/`
- **No manual compilation needed** - hook runs before every `rebar3 eunit`

**Compilation Workflow:**
```
Developer runs: just test-runtime OR rebar3 eunit (in runtime/)
  └─> rebar3 pre-hook runs: escript apps/beamtalk_runtime/test_fixtures/compile_fixtures.escript
      └─> cargo build (skipped when BEAMTALK_RUN_ONLY=1, as `just run-test-runtime` sets) - ./target/debug/beamtalk
      └─> Uses ./target/debug/beamtalk to compile tests/repl-protocol/fixtures/counter.bt
      └─> Copies bt@counter.beam into runtime/_build/*/lib/beamtalk_runtime/test/
  └─> Tests run with compiled fixtures available
```

**Note:** For REPL TCP-protocol tests with full compilation pipeline, see `tests/repl-protocol/`.

**Example:**
```erlang
spawn_zero_uses_default_state_test() ->
    %% spawn/0 passes empty map to init, which merges with defaults
    Object = 'bt@counter':spawn(),
    ?assertMatch({beamtalk_object, 'Counter', 'bt@counter', _Pid}, Object),

    %% Extract pid from #beamtalk_object{} record (element 4, 1-indexed)
    Pid = element(4, Object),

    %% Verify default value is 0
    {ok, Value} = gen_server:call(Pid, {getValue, []}),
    ?assertEqual(0, Value),

    gen_server:stop(Pid).
```

---

### 7a. Operand-order check (BT-4591)

Core Erlang leaves operand evaluation order unspecified: erlc evaluates a list
cell's tail before its head and a map literal's last pair first. In debug
builds the codegen driver (`generate_module_with_warnings`; the REPL assembler
drives its own generator and is not scanned) scans every module it generates
(`core_erlang/operand_order_check.rs`) and reports a `RacingOperands`
verifier finding for any list cell or map literal holding two or more operands
that can run code (a `call`/`apply`/`primop`, not a variable or literal; pure
projections such as `erlang:element` over variables are exempt). Because it
runs inside the compiler, `just test-stdlib`, `just test-bunit` (the
`verify-threaded-ir` corpus) and every codegen unit test enforce it.
It scans list cells and map literals only (not tuple elements or direct `call`
argument lists). `crates/beamtalk-codegen/src/core_erlang/tests/racing_operand_corpus.rs` proves it fails on a
reintroduced in-place builder (`Fault::OperandsInPlace`).

#### Codegen fault injection (BT-4688)

A *fault* switches one lowering back to a pre-fix (or deliberately wrong)
shape so a verifier check or corpus test can be shown to fire on a real
compile. Every fault is a variant of `Fault` in
`crates/beamtalk-codegen/src/core_erlang/fault.rs`, switched on with
`fault::with(Fault::X, || ...)` (or `fault::set` to hold one across several
compiles) and read in production code with `fault!(X)`. Add a new fault as a
variant plus a `fault!` call at the site; never a per-file static or an
always-true probe function.

The registry exists only under `cfg(any(test, feature = "test"))`. In any
other build (including `beamtalk-cli`'s release binary) `fault!(X)` expands
to the constant `false` and no registry, enum or thread-local is compiled.
A crate whose integration tests need a fault enables the codegen `test`
feature in its `[dev-dependencies]` (`cfg(test)` does not cross crate
boundaries); `beamtalk-repl` does so for `repl_loop_body_return`. Test-only
observation probes (the synced-call gap log, producer recorders) are gated
the same way but are not faults.

### 7b. Corpus `.core` Diff Harness (BT-3509)

Proves a codegen refactor is byte-identical (or shows exactly its intended
diff) by compiling the full stdlib + bootstrap-test corpus to Core Erlang
twice — once from the current checkout, once from another ref — and diffing
the two trees. `just verify-threaded-ir` catches a *malformed* `ThreadedIr`
graph; this catches a *well-formed* graph that renders to different text,
which is the failure mode ADR 0122's migration series (BT-3508) exists to
guard against.

**Location:** `scripts/ci/core-diff.just`, which the Justfile imports (`core-diff-snapshot`,
`core-diff-base-snapshot`, `core-diff`, `core-diff-relocation` recipes), `scripts/ci/core_diff_normalise.py`, `crates/beamtalk-cli/src/commands/util.rs`
(`core_output_dir`, `CoreOutputDir::snapshot_only`).

**Corpus:** `stdlib/src/*.bt` (via `build-stdlib`), `stdlib/test/*.bt` +
`stdlib/test/fixtures/*.bt` (via the `test` command), and
`stdlib/bootstrap-test/*.btscript` (via `test-stdlib`) — the same corpus
`just verify-threaded-ir` already compiles.

**Usage:**
```bash
# Snapshot the current checkout's generated .core into a directory:
just core-diff-snapshot target/core-diff/head

# Full comparison against origin/main (or any ref), in its own git
# worktree so neither checkout is disturbed. Non-zero exit on any diff:
just core-diff
just core-diff some-other-branch-or-tag

# Build only the base side of that comparison (what CI caches, below):
just core-diff-base-snapshot origin/main target/core-diff/base

# Diff HEAD against a base snapshot you already have, skipping the base
# worktree build. Opt-in by design: `core-diff` never reuses a base
# snapshot it wasn't explicitly handed, so a stale one from an earlier
# run can't be compared against by accident.
just core-diff origin/main target/core-diff/base
```

**Trust for the base worktree (BT-4959):** `core-diff-base-snapshot` and
`core-diff-relocation` build a second checkout of this repository, and mise
refuses an untrusted `mise.toml` there. The recipes set
`MISE_TRUSTED_CONFIG_PATHS` to exactly that worktree for the commands they
run in it, so no manual `mise trust` is needed and the global mise trust
store is never written.

**Fallback (own-tree method):** if the recipe cannot run, take the snapshot
on `main` and on your branch yourself, then compare:

```bash
git switch --detach origin/main && just core-diff-snapshot target/core-diff/base
git switch -                    && just core-diff-snapshot target/core-diff/head
python3 scripts/ci/core_diff_normalise.py target/core-diff/base
python3 scripts/ci/core_diff_normalise.py target/core-diff/head
diff -ru target/core-diff/base target/core-diff/head
```

**CI trigger (BT-4959):** `.github/workflows/label-checks.yml` calls `core-diff.yml` and has no
`paths:` filter. A PR carrying `ci:core-diff` or `core-diff:enforce` always gets a run,
whatever files it changes; without either label the job is skipped.

**Snapshot-only mode (BT-3887):** the harness only ever reads `.core`, so
`core-diff-snapshot`'s default `MODE=snapshot-only` sets
`BEAMTALK_CORE_SNAPSHOT_ONLY=1` and each of `build-stdlib`, `test-stdlib`
and `test` returns as soon as its last `.core` is written — no `.beam`
compile, no `.app`/`builtins.rs`/`.hrl` generation, and none of the
bootstrap-test or BUnit test bodies run (those are `test-beam`'s job).
`core_output_dir` reads the flag alongside the directory (and rejects it
without one) and exposes it as `CoreOutputDir::snapshot_only`, which each
command checks at exactly one point: after its last `.core` write, before
its first `.beam`/test-execution step. That placement is the invariant the
mode depends on — a snapshot-only run must leave the *same* set of `.core`
files a full run does. `MODE=full` runs the three commands to completion as
before, and `just core-diff-modes` (BT-3934) snapshots the checkout once in
each mode and fails if `diff -r` of the two output directories is non-empty.
CI makes the same comparison in one job, `core-diff-modes` (in `ci-by-path.yml`): it takes the
snapshot-only, the full and the relocated snapshot one after the other and compares them (`just
core-diff-compare-ci`). It runs on a pull request when the `core_diff_modes` path gate in
`scripts/ci/ci-table.toml` matches: `build_stdlib/`, `test.rs`, `test_stdlib.rs`, `util.rs` (under
`crates/beamtalk-cli/src/commands/`), `scripts/ci/core_diff_normalise.py`, `scripts/ci/core-diff.just`
or the workflow itself. Other changes to the Justfile don't start it:

```bash
just core-diff-modes   # Linux and macOS; prints a success line when identical
```

**How it stays deterministic:** `build-stdlib`/`test`/`test-stdlib` normally
treat `.core` as a throwaway intermediate on the way to `.beam` and compile
it into an auto-deleted tempdir. Setting `BEAMTALK_CORE_SNAPSHOT_DIR` (which
`core_output_dir` checks before falling back to a tempdir — one resolver
shared by all three call sites) keeps them instead. Two further quirks of
real compiler output would otherwise make two snapshots of identical source
diff as different, so `core-diff-snapshot` normalises them away in the
snapshot's own copy (it changes no codegen):

- Every source file's **absolute path** is embedded into its own `.core` for
  BEAM stacktraces — the `'file'` module attribute and a `{'file', Path}`
  annotation on nearly every statement. Two checkouts at different absolute
  paths would otherwise diff on every line. Collapsed to a `stdlib/`-relative
  path. The quoted-string form is rewritten by a `sed` in the recipe.
- The same absolute source path is embedded as a **binary literal** — one
  `#<N>(8,1,'integer',['unsigned'|['big']])` segment per byte — in
  the test fixtures' source-path literals (BT-4939). `sed` cannot see through
  that encoding, so
  `scripts/ci/core_diff_normalise.py` decodes each literal and, when it is an
  absolute path with a `/stdlib/` component, rewrites it to `stdlib/...` in
  the same encoding. Only that prefix changes: a different relative path or
  file name still diffs (self-tested by `just test-core-diff-normalise`, part
  of `just lint`). With `--root` the snapshot recipe also fails if the
  checkout path survives anywhere, plain or encoded, so a new
  checkout-dependent encoding is caught at snapshot time. `just core-diff`
  re-applies the (idempotent) script to both sides, so a base snapshot built
  or cached before this fix still compares equal.
  `just core-diff-relocation` is the end-to-end self-check: it snapshots the
  commit here and from a worktree at a different path and fails on any
  difference (CI: part of the `core-diff-modes` job).
- Every class's `__beamtalk_meta` bakes in a `beamtalk_version` build
  provenance binary (ADR 0098 Phase 3, derived from `git describe`) and an
  `otp_release`. Real and desirable in a shipped `.beam`, but exactly the
  per-build noise this harness must not compare on. Blanked out.

**Bootstrapping note:** `core-diff`'s baseline mode runs `core-diff-snapshot`
*inside* a worktree checked out at the base ref, so that ref must itself
carry this harness. True for any commit once BT-3509 has landed on `main` —
which is why it's Phase 0 of its epic and blocks every other issue in it —
but not for a branch diffed against a pre-BT-3509 `main`.

**CI:** opt-in. The Core Diff workflow (`.github/workflows/core-diff.yml`)
runs on any PR that carries the `ci:core-diff` label, whatever files it
changes (no `paths:` filter, see the CI trigger note above), reporting any
diff to the job summary without failing the build. The `core-diff:enforce` label also runs it, and makes a real diff
fail the job. Adding either label starts a run. It used to run on every
codegen PR, but nothing read the report and it cost about 19 runner-minutes
per run (BT-4609); run `just core-diff` locally for the same report.

The job diffs against the first parent of the PR's merge commit (the `main`
commit it was built on, BT-6070), not `github.event.pull_request.base.sha`,
which can lag current `main`, and not a freshly fetched `origin/main`, because the base side is
cached (BT-3887): `core-diff-base-snapshot` builds it from a worktree of
that commit alone, so it's a pure function of the SHA. Cache entries saved
from a PR branch are visible only to that branch (and the job only runs on
pull requests), so in practice the base is built once per PR per base SHA:
every later push to the same PR reuses it, while a second PR on the same
base builds its own. The `actions/cache` key is
`core-diff-base-<os>-<base sha>-<hash of Justfile + core-diff.just + .tool-versions>` — the
first two cover the `core-diff*` recipes that drive and normalise the
snapshot, `.tool-versions` the OTP that compiles it — and there are no
`restore-keys`, since a near-miss is the wrong base, not a usable one. On a
hit, `target/core-diff/base` is restored and handed to `just core-diff
<sha> target/core-diff/base`, skipping the base worktree build entirely; on
a miss, the job runs `core-diff-base-snapshot` first and saves the result
(only after that build succeeds, but regardless of whether the diff then
finds differences). The job summary says which happened. `just core-diff`
with no cache is unchanged: it builds the base side itself.

---

### 8. REPL Protocol Tests

REPL protocol integration tests that require a running workspace (a detached BEAM node serving the REPL WebSocket). (Previously called "E2E tests" — renamed in BT-2085 because they exercise one specific surface, not "end-to-end across surfaces". Cross-surface parity tests live under `tests/parity/`.)

**Location:** `tests/repl-protocol/`

**Test cases:** `tests/repl-protocol/cases/*.btscript` — grows continuously; get the current total with:
```bash
find tests/repl-protocol/cases -name '*.btscript' | wc -l
```

**Test harness:** `crates/beamtalk-cli/tests/repl_protocol.rs`

**What they test:**
- Workspace bindings (`Workspace bind:as:` / `Workspace bindings`) and the class-side facades that need a live workspace (`Workspace`, `Transcript recent`/`clear`)
- REPL commands (`:sync`, variable persistence)
- Sends to actors
- `ERROR:` assertion patterns
- Integration between the compiler port and runtime

**When to use REPL-protocol tests:**
Only for tests that genuinely need a running workspace. Most language feature tests belong in `stdlib/test/*.bt` as BUnit tests (see section 4b).

**Test file format:**
```smalltalk
// Test workspace bindings
Transcript show: "Hello"
// => nil

// Variable persistence across expressions
x := 42
// => 42

x + 1
// => 43
```

**Running:**
```bash
# Run REPL protocol tests only
just test-repl-protocol

# Or via cargo directly
cargo test --test repl_protocol -- --ignored

# Run with verbose output
cargo test --test repl_protocol -- --ignored --nocapture
```

**Adding a new REPL-protocol test case:**
1. Create `tests/repl-protocol/cases/my_feature.btscript`
2. Add expressions with `// =>` expected results
3. Run `just test-repl-protocol`

**Note:** Before adding here, consider whether the test needs the REPL. If it tests pure language features, add it to `stdlib/test/*.bt` as a BUnit test instead (see section 4b).

**Error testing:**
```smalltalk
undefined_var
// => ERROR: Undefined variable
```

See [tests/repl-protocol/README.md](../../tests/repl-protocol/README.md) for full documentation.

### 9. Cross-surface Parity Tests (BT-2077)

Drives the same input through every public surface of the compiler stack
(REPL, MCP, CLI, LSP) and asserts the observable behaviour is equivalent.
Catches surface drift early — without this layer, a regression that affects
only the MCP `evaluate` tool would slip through both the REPL E2E suite and
the BUnit suite.

**Location:**
- Cases: `tests/parity/cases/*.parity.bt`
- Fixtures: `tests/parity/fixtures/`
- Harness crate: `crates/beamtalk-parity-tests/`

**What they test:**
- Literal evaluation (REPL + MCP) — same value
- Project loading (REPL + MCP + CLI) — same class set
- Lint (MCP + CLI) — same diagnostic count on a clean project
- BUnit test execution (REPL + MCP + CLI) — same pass/fail outcome
- Diagnostics on a broken file (CLI + MCP + LSP) — every surface flags it

**Case file format:**

```text
// @input
3 + 4
// @surfaces repl, mcp
// @expect 7
```

An optional `// @op <op>` line after `// @surfaces` picks what each surface does with the input:
`eval` (the default), `load`, `lint`, `test` or `diagnose` (`Op::parse` in
`crates/beamtalk-parity-tests/src/cases.rs`).

Three expectation directives are supported:

| Directive | Meaning |
|-----------|---------|
| `// @expect <text>` | Every surface must produce this normalized value |
| `// @expect-classes A, B, …` | Every surface must observe at least these class names |
| `// @expect-diagnostics N` | Every surface must report (≥) N diagnostics; `0` means exactly zero |

The harness recognises four placeholder tokens in the input (`resolve_placeholders` in
`crates/beamtalk-parity-tests/tests/parity.rs`):

* `<project>` — replaced with the staged temp copy of `tests/parity/fixtures/simple_project/`
* `<bad_file>` — replaced with the staged copy of `tests/parity/fixtures/diagnostic/bad_syntax.bt`
* `<test_runner_project>` — replaced with the staged copy of `tests/parity/fixtures/test_runner_project/`
* `<mixed_project>` — replaced with the staged copy of `tests/parity/projects/mixed/`

**Workspace pool:** all REPL and MCP cases share a single workspace started
once per harness run. The pattern is borrowed from `crates/beamtalk-mcp/src/client.rs::tests`.

**Running:**
```bash
just test-parity
```

**When to add a new case:**
- A new operation appears on more than one surface
- A bug fix corrected a divergence between surfaces — add a regression case
- A surface gets a new tool/command that maps to an existing REPL op

### 10. LiveView IDE Tests

The Phoenix LiveView IDE under `editors/liveview` is tested in four layers,
gated by tags in `test/test_helper.exs`:

| Layer | Tag | Needs | Example |
|-------|-----|-------|---------|
| Pure / unit | *(none — bare `mix test`)* | nothing | `test/bt_attach/doc_format_test.exs` |
| LiveView integration | *(none)* | the `StubWorkspaceClient` stub | `test/bt_attach_web/live/next/editor_test.exs` |
| Workspace integration | `:workspace` | a live workspace node + `BT_WORKSPACE_COOKIE_FILE` | `test/bt_attach/workspace_test.exs`; CI runs every file `scripts/ci/liveview-workspace-test-files.sh` lists |
| Browser e2e | `:playwright` | a workspace node **and** Playwright/Chromium (`PHX_PLAYWRIGHT=1`) | `test/bt_attach_web/next_browser_test.exs` |

The bare `mix test` lane (the `liveview` CI job) runs the first two layers
against the stub, so the full LiveView render path is covered without a node;
the `:workspace` / `:playwright` lanes run in the `e2e` CI job. The
`:workspace` step runs every test file with a `:workspace` tag (any form:
`:workspace`, `workspace: true`, in a list) except the `:playwright` browser
files (`scripts/ci/liveview-workspace-test-files.sh`, BT-5838), so a new
`:workspace` file needs no workflow change. Keep Playwright tests in their own
file under `@moduletag :playwright`: a file that mixes them with other
`:workspace` tests fails the listing. Locally, start a
workspace (`beamtalk workspace create NAME --background --persistent`) and run
`BT_WORKSPACE_NODE=beamtalk_workspace_NAME@localhost
BT_WORKSPACE_COOKIE_FILE=~/.beamtalk/workspaces/NAME/cookie mix test --only
workspace $(../../scripts/ci/liveview-workspace-test-files.sh)` from
`editors/liveview`.

**How the pages look (BT-7493).** `just look-check [PAGE...]` opens the IDE's pages with a clone
of beamtalk-willow and a recorded conversation, in Chromium and WebKit, at 1280 and 390 pixels,
light and dark, and reports by rules what looks broken, with pictures in `target/look/report`.
The nightly's `look-check` job (`look-check.yml`) runs `just test-look-rules` and then every page.
What it finds stands in one GitHub issue, "How the IDE looks: findings", which the first run
without a finding closes. It doesn't run on pull requests, isn't in the `needs` of
`publish-nightly`, and what it finds doesn't make it red: only a page that can't be opened, a failed
build or a failed test of the rules does. A new page of the IDE gets a line
in `editors/liveview/look/pages.js`; what is right in spite of a rule gets an exception there, with
its reason. See [`scripts/look/README.md`](../../scripts/look/README.md).

**Known coverage note — doc-comment rendering (BT-2558):** a method's
documentation on the IDE's pages is covered at two seams —
`beamtalk_repl_ops_browse_tests` asserts `browse-method-source` carries
`doc`/`signature` (from a `beamtalk_object_class` fixture that populates
`__doc__` directly), and the LiveView tests of the class's page and
`doc_format_test.exs` assert that the payload is shown as escaped HTML (against
a stub). The compiler seam — that a `///` comment in `.bt` source actually flows
through to `__doc__` / `get_doc` at runtime — is exercised by the `help:` tests
(`beamtalk_repl_docs` / `beamtalk_facade_test.bt`), **not** through the
browser; if doc-comment rendering regresses, check those suites in that order.


---

### Documentation Examples (`just test-learn`)

`just test-learn` runs every ` ```beamtalk ` block of the learning guide
(`docs/learning/`) and of the published reference pages: the language guide (`docs/guide-*.md`),
`beamtalk-tooling.md`, `beamtalk-agent-native-development.md`, `beamtalk-native-erlang.md`,
`beamtalk-syntax-rationale.md`, `known-limitations.md`, `beamtalk-packages.md`, `beamtalk-upgrading.md`
and the repository `README.md` (BT-6175). It is `beamtalk test-docs` over those pages, and CI's
`test-integration-b` runs it as `just run-test-learn` when the `learn` path gate matches: a change
to one of those pages, `docs/learning/`, the compiler crates, the runtime or `stdlib/`.

**An unmarked block is run.** Each page gets a fresh workspace node and one REPL session, so
variables and classes carry from block to block in document order, and the examples run the way a
reader would run them. Pages run in parallel (up to four nodes).

**`// =>` is what the REPL prints.** The expected text is compared exactly with the REPL's display of
the value: the reply of the REPL protocol rendered by the same formatter the interactive REPL uses
(`beamtalk_repl_protocol::format`), not a raw term dump. So write `"abc"`, `#(1, 2, 3)`, `Point(3, 4)`,
`Counter` as you see them in `beamtalk repl`. Rules:

| You write | It checks |
|---|---|
| `expr  // => value` or `// => value` on the next line | the display of the result equals `value`; a `_` is a wildcard (`#Actor<Counter,_>`; `_` alone matches anything) |
| `expr  // => ERROR: text` | the expression fails (a runtime error or a compile diagnostic) and its message contains `text`, or its error kind is `text` (`// => ERROR: empty_collection`) |
| `expr` with no `// =>` | the expression is run and must succeed |
| `// => value  // note` | a second `//` after whitespace, outside a string, starts a comment, so an example can annotate its result |

A multi-line expression (an open block, a keyword message, `|>` stages) or a whole class or method
definition (`Object subclass: Foo ...`, `Foo >> bar => ...`) is one unit. A page's `<!-- btfixture: path.bt -->`
files are loaded into its session first, and a block that defines a `TestCase subclass:` is compiled
and run through BUnit, as before.

**Not-run blocks.** A block that is illustrative, needs a second node, shows a compile error you do not
want to assert, or is a fragment is excluded by a marker on the line before its fence:

```markdown
<!-- btskip: needs a second node -->
```

The reason is required (a bare `<!-- btskip -->` fails the run) and is shown with the count. The
marker is the only way to exclude a block, so there is no silent skipping: a block with no `// =>`
is run, not ignored. A block that only shows an error should assert it (`// => ERROR: text`) rather
than being marked. The marker and the block/unit rules live in
`crates/beamtalk-cli/src/commands/doc_blocks.rs`, which the stdlib `///` example runner
(next section) reuses. A ` ```beamtalk ` fence that is never closed is an error naming the file and line,
so a stray fence cannot silently drop an example.

**The ratchet.** The run prints `not-run blocks: N` and compares each page's count with its line in
`scripts/ci/doc-skip-budget.txt` (`<page><TAB><count>`; a page not listed has a budget of 0). A count that
differs fails the run in both directions: adding a marker needs a reviewed edit to the budget, and
making a marked example run means lowering the number in the same change. A budget line for a page that
was not run (renamed, deleted, no blocks left) is stale and fails too. Prefer fixing the example to
raising a number.

Run one page: `target/debug/beamtalk test-docs docs/known-limitations.md` (add `--skip-budget
scripts/ci/doc-skip-budget.txt` to check the ratchet). A failure prints `file:line`, the expected
text, the REPL's display and the raw reply with its `value_type`.

### Stdlib `///` Examples (`just test-stdlib-docs`)

`stdlib/src/*.bt` holds the examples `beamtalk doc` publishes as the API reference, written as
` ```beamtalk ` blocks in `///` comments with `// =>` expected values. `just test-stdlib-docs` (BT-6176)
runs them: it is `beamtalk test-docs --doc-comments --fixtures stdlib/doc-fixtures stdlib/src`, the same
runner, display form, `ERROR:` and `_` rules, `// =>`-annotation and not-run marker as the docs recipe above.
CI's `test-integration-b` runs it as `just run-test-stdlib-docs` under the same `learn` path gate as
`test-learn` (a change to `stdlib/`, `crates/`, `runtime/`, ...).

What differs from a Markdown page:

- **Only a block with a `// =>` line is an example.** A block that merely shows a class definition or a
  call has nothing to check and is not run. Those blocks are counted per file under `<file>#unasserted` in
  the budget, so deleting an example's `// =>` to make it pass fails the ratchet instead of dropping it unseen.
- **Each block gets a session of its own** on the file's node, so one example's variables never leak into
  the next, and every example is written to be copy-pasteable on its own. Say what it needs: define the
  variables it uses (`aCounter := Counter spawn`).
- **Receivers come from named fixtures.** The `.bt` files of `stdlib/doc-fixtures/` are loaded into every
  session: `Counter` (an `Actor` with a `count` state, an `increment` method and a `count` getter) and `Point` (a `Value` with `x`, `y`).
  Use them instead of inventing a placeholder receiver (`counter`, `WebApp`, `worker`); add a fixture
  there only when several files need the same receiver.
- **The marker is `/// <!-- btskip: reason -->`** on the line before the fence. The reason is required.
  Use `BUG: <one-line description>` when the example is right and the method is wrong, so a not-run
  count can be traced to the bugs behind it; otherwise say why it cannot run (`illustrative: ...`,
  `needs a second node`, `nondeterministic: ...`).
- **`// =>` is the REPL display, not source form.** Inside a collection, elements print in source form:
  symbols with their `#` and strings quoted (`#(#a, "b")`), and a list of code points prints as a list of
  integers. A symbol on its own prints with its `#` too (`// => #temporary`; BT-6228), and a string
  containing `{` prints as `\{`. An example whose expected value is prose
  (`// => true or false`, `// => 0.0..1.0 float`) or abbreviated (`#(Actor, ...)`) either gets a
  checkable value or is marked not run.

The not-run count is printed (`not-run blocks: N`) and is a ratchet in
`scripts/ci/stdlib-doc-skip-budget.txt`, one `<file><TAB><count>` line per `stdlib/src` file, with the same
both-directions rule as `doc-skip-budget.txt` (the recipes pass `--full-budget`, which judges every line, so a line for
a page or file that is gone or no longer requested fails; without it only lines under the paths you ran are judged, so a
single-file run with `--skip-budget` works; paths are normalised, `./stdlib/src` is `stdlib/src`). A failure prints `file:line`, the expression, the expected
text and the REPL's display. Run one file with
`target/debug/beamtalk test-docs --doc-comments --fixtures stdlib/doc-fixtures stdlib/src/integer.bt`.

**After changing `///` text in `stdlib/src`.** Doc strings are embedded in two generated files, and CI checks both. The
`<!-- btskip: reason -->` marker lines are stripped from every displayed doc string (`beamtalk doc`, `:help`, MCP, LSP hover,
the builtins table) but stay in the source, so editing a marker changes neither file; any other `///` edit does.
- `just build-stdlib` regenerates `crates/beamtalk-core/src/semantic_analysis/class_hierarchy/generated_builtins.rs`
  (checked by `just verify-generated-builtins`).
- `just build-corpus` regenerates `crates/beamtalk-examples/class_corpus.json` (checked by the test
  `class_corpus_is_up_to_date`; a stale corpus also makes the version test fail with a `.dirty` suffix).

Run both and commit both files.

`just test-example-docs` runs the `///` examples of every package under `examples/` the same way, with the package built and its classes loaded (BT-7040). It runs nightly only (`nightly.yml`, job `eunit-one-node`), not on pull requests.

## CI Pipeline

The [CI workflow](../../.github/workflows/ci.yml) runs on every PR:

**Where the implementation differs from ADR 0159.** This section describes CI as built; where the
[ADR](../ADR/0159-how-tests-are-built-split-and-run.md) says otherwise, the workflows and
`scripts/ci/ci-table.toml` win:

- **Rust shards: four, not three.** Decision 8's table says `rust ... 3`; BT-6076 measured three shards at
  5.8 minutes of tests each, over the five-minute aim, so `test-rust` has `shards = 4` (decision 5's own text
  records this).
- **The corpus tier does not need `build`.** Decision 8 lists `corpus  build  2`; `corpus.yml` and the
  queue-only `test-corpus` job build for themselves (`.github/actions/corpus-tier`), two shards. Decision 10's
  move to four shards waits for the merge queue, which is not on.
- **More jobs than the table's rows.** `docs-checks`, the desktop, macOS and release checks and
  `core-diff-modes` have rows in `ci-table.toml` too.
- **Two budgets are still provisional.** BT-6158 re-derived the per-job budgets that build-once left provisional
  from 20 runs; those of the two integration jobs, which exchanged two steps on 2026-12-24, are estimates until they have a sample (see
  Pull-request time below).

### Few entries in the list of checks

GitHub lists every job of every workflow a pull request starts, the skipped ones too. So a check that
few pull requests need does not get a job of its own in `ci.yml` (2026-12-24, `just test-ci-ok` checks both):

- **Checks some paths need:** `ci.yml`'s `by-path` job calls `ci-by-path.yml` with `test-desktop`,
  `test-macos-os` and `core-diff-modes`. When none is needed, that is one skipped entry. They are required
  as before: `ci-ok` needs `by-path`, whose result is the worst of the jobs inside. A job inside may be
  skipped only by an input that is a path gate, and `by-path` must run whenever one of those is true.
- **Checks a label asks for:** `label-checks.yml` calls `by-label.yml`, which calls the workflow of each label.
  One skipped entry without a label. See Opt-in CI checks.
- **Short checks** are steps of a job with the same set-up: `lint` tests the VS Code extension (`vscode`), `test-beam` runs Dialyzer (`runtime` or `otp_window`),
  and `build` prints the OTP matrix. They run even when a step before them failed, and keep their own time limits.

### The CI table (BT-6086, ADR 0159 decision 8)

`scripts/ci/ci-table.toml` is the one place to change what CI runs. Per `ci.yml` job it
holds the ADR group, the job's `needs`, the `changes` outputs that gate it, its shard
count and its `just` recipes; and, as `[gate.*]`, every path gate. Its readers:

- `ci.yml`'s `changes` job: `bt-ci ci-table shards` is the `shards` output, and the `test-rust`
  and `test-corpus` matrices are `fromJSON(needs.changes.outputs.shards)['<job>']`;
  `bt-ci ci-table gates` computes every path-gate output from the
  `[gate.*]` tables, so no pattern list is written in the workflow.
- The Justfile: `linux_rust_shards` is the `test-rust` row's `shards`, and `just ci-changed`
  asks `bt-ci ci-table match <gate>` for each skip it makes (`rust` is CI's own gate;
  `workspace`, `parity`, `cluster`, `erlang` and `install` are `scope = "local"`).
- `bt-ci ci-table check` (part of `just test-ci-ok`): each row agrees with `ci.yml` (the job
  exists, its `needs` and the `changes` outputs its `if:` reads), every `ci.yml` job has a
  row (the jobs of `ci-by-path.yml` too, as if they stood in `ci.yml`), a sharded job's matrix is the table expression and not a literal, the Justfile and the
  corpus-tier action read the count from the table, and `corpus.yml` and `platform-checks.yml`
  (no `changes` job there, so a literal list) match the table's numbers.
- `just check-ci-recipes` (part of `lint`): see below.

To change a shard count, edit `shards` in the table; to gate a job on other paths, edit its
`[gate.*]`; the check names anything else that has to follow. The recipe lists in the
workflow's steps stay in `ci.yml` (a step carries its name, `if:` and environment), and the
check keeps them equal to the table's `recipes`.

`just ci` runs what `ci.yml` runs (BT-6047). `scripts/ci/ci-recipes.toml` keeps the rest
of that mapping: it lists
the recipes `just ci` does not run (`[ci_only]`, each with a reason: for example
`test-desktop` needs the Tauri system packages, `run-otp-matrix` only prints a matrix,
`run-test-fixture-readers` is a subset of `test-corpus`, and `run-test-rust-shard`,
`unpack-build`, `run-dialyzer-specs`, `run-check-rust-linux-partition`,
and `core-diff-compare-ci` only make sense as CI's split of work `just ci`
does whole). `just check-ci-recipes` (part of
`lint`) fails when `ci.yml` calls a recipe that is neither reachable from `ci` nor
on that list, when a row of `ci-table.toml` no longer matches `ci.yml`, or when `ci-changed` leaves a
recipe out without a `[ci_changed_skips]` reason. Add a CI job's recipes to the
table, and to a `ci-group-*` recipe, in the same change. The `ci-group-*` recipes below are
how `just ci` schedules the recipes on one machine (ports, `nice`, the rebar3 build dir); the
shard counts and path gates are the table's.

After one `just build` and `just pack-build`, `ci` runs seven groups concurrently, then `ci-group-relocation` alone (the CPU-bound Rust groups, `ci-group-rust`, `ci-group-release` and `ci-group-relocation`, under `nice`, so the groups that start BEAM nodes, whose tests have timeouts, are not starved) and prints each one's
time; a failed group's last 200 log lines are printed at the end, and every log is
in `target/ci-logs/<group>.log`. Recipes inside a group run one after another, each with `just --no-deps`, so
a group runs the run-only forms against the one build.

| Group | Recipes | Why it is a group |
|-------|---------|-------------------|
| `ci-group-rust` | `run-test-rust`, `run-test-corpus`, `run-check-slow-cli-tier`, `run-test-cli-slow`, `run-test-hermetic-home`, `test-doctests` | No BEAM node at test time |
| `ci-group-release` | `check-release-build`, `core-diff-modes` | A release build in its own target dir, and `.core` snapshots |
| `ci-group-relocation` | `core-diff-relocation` | Runs alone, after the others: it builds a worktree at another path into this checkout's `target/`, overwriting the binaries and test executables the other groups use |
| `ci-group-static` | `check-cli-reference`, `verify-generated-builtins`, `check-codegen-boundary`, `check-surface-drift`, `test-grammar`, `test-github-extension`, `test-vscode` | Source and generated-file checks |
| `ci-group-lang` | `run-test-stdlib`, `run-test-bunit`, `run-test-metamorphic`, `run-test-examples`, `run-build-examples`, `run-test-learn`, `run-test-stdlib-docs`, `verify-threaded-ir` | `beamtalk test` and `build` over the stdlib, examples, learning guide and stdlib `///` examples |
| `ci-group-erlang` | `lint`, `run-test-runtime`, `build-rust-release`, `test-install` | Everything that runs rebar3 in `runtime/_build` (`lint` runs Dialyzer); two rebar3 runs there collide. `test-install` runs without its dependencies, on the release binaries `build-rust-release` makes |
| `ci-group-workspace` | `run-test-integration`, `run-test-mcp`, `run-test-parity`, `run-test-repl-protocol` | Boots workspaces |
| `ci-group-cluster` | `test-cluster` | Starts and stops its own epmd |

Each group gets its own `ERL_EPMD_PORT`, so one group's `epmd -names`/`-kill` never
sees another's nodes. The parity suites (`parity`, `diagnostic_parity`,
`lsp_parity`) are one test binary, so `just test-parity` links once and boots its
pooled workspace once.

### The OTP window: one version on `main`, all of it nightly (BT-6082, ADR 0159 decision 2)

The BEAM suites are `test-beam`, whose last step is Dialyzer, and `test-runtime`. They are the
jobs whose result depends on the OTP version; every other suite runs on the OTP in
`.tool-versions`. `otp-support.toml` declares the window (ADR 0125 §3.1), and the
`build` job turns it into the matrix, with `beamtalk otp-matrix` as the one reader.

| Run | OTP versions the BEAM suites run on |
|-----|-------------------------------------|
| Pull request | The newest in the window |
| Pull request that changes `otp-support.toml`, `.tool-versions` or `runtime/rebar.config*` | Every one (the `otp_window` path gate in the `changes` job) |
| Push to `main` | The newest in the window |
| Nightly (`nightly.yml`, through `otp-window.yml`) | Every one |
| Release (`release.yml`) | Every one: it uses the commit's green window run, or runs `otp-window.yml` itself before it creates the release |
| Manual `ci.yml` dispatch, merge-queue entry | Every one (the queue is off; ADR 0159 open question 9 decides whether the window moves there) |

**What `main` tests (owner decision 2026-12-23).** On a push to `main`, `ci.yml`, `corpus.yml`,
`full-env.yml`, `ci-platforms.yml` and the two LiveView workflows finish the run that is going and keep only
the newest waiting one, as `edge.yml` does. A running run is never cancelled. When merges land faster than a
run takes, the ones in between get no run of their own: theirs ends as `cancelled` without starting a job. So
a run tests a range of commits, and a red `main` means "since the last green commit"; `ci-triage.yml` names
that range. A re-run of an old push run gets a group of its own, so it doesn't replace the newest waiting merge.
In `edge.yml` the publishes of all runs still go one at a time. A publish whose
commit is older than the one `edge` has now fails (`bt-ci rolling-not-older`, BT-7043), so re-running an old edge
run can't put its build back; to publish `edge` again, dispatch `edge.yml` on `main`. A re-run uses the workflow
file of its own commit, so don't re-run an edge or nightly run from before these checks (2026-12-24). The check reads the tag, which
a publish moves last, so the tag names the last build that was published completely. After a publish that failed
between the assets and the tag, an older build that is newer than the tag may still be published: it replaces a
half-published release with a complete one.

**Re-running a nightly.** On `main`, `nightly.yml` has one run at a time: a re-run or a dispatch waits for the
running one and never cancels it (GitHub keeps one waiting run, the newest). As long as `nightly` has no newer
build, "Re-run failed jobs" works for any job. After a newer build was published, `publish-nightly` refuses the
older commit, and `liveview-ide`, `vscode-extension` and `notify-uat` refuse when `nightly` has any other commit than theirs
(`bt-ci rolling-not-older --same`). They refuse too after a newer publish that failed halfway: the tag still names
the older commit then, but the release is titled `Publishing <sha>` until a publish is complete. So an old run can neither replace the IDE archives or the `.vsix` nor send uat a mix of two
builds. To publish `nightly` again, dispatch `nightly.yml` on `main`. `test_merge_queue.py` pins this (BT-7065).

To test one commit of it, dispatch the workflow on a branch or tag at that commit
(`gh workflow run ci.yml --ref <tag or branch>`; a dispatch does not take a bare SHA): it is keyed on its
commit, so a push neither replaces it nor waits for it. A release does not need the push run: `window-gate`
runs the OTP window itself when the commit has none, and warns, with that command, when no `ci.yml` run of
the commit is green. `test_merge_queue.py` (`NewestMergeOnMain`) pins the groups.

**A cancelled pull-request run ends late, and `ci-ok` stays `always()` (BT-7022).** A new push cancels the
pull request's old run, but that run ends only when its `ci-ok` has had a runner, and the new run waits for
that. With a full queue this took over ten minutes; ending the old run by hand (`gh api -X POST
repos/{owner}/{repo}/actions/runs/{run_id}/force-cancel`) releases it. `if: ${{ !cancelled() }}` on `ci-ok`
would avoid the wait, but a required check that ends as `skipped` counts as passed. In this repository's
history such a job ended as `cancelled`, which does not count, in 7 of 7 cancelled runs (2026-12-23), but
GitHub does not document it, and the merge gate must not rest on that. The documented way is a concurrency
group per job and matrix leg instead of one for the workflow, about 20 blocks and a test that none is missing.
`main` is not affected: a running run there is never cancelled, and a replaced waiting one has no jobs.

**What each channel has passed.** A green `main` means one OTP version, not the window.

| Channel | Has passed |
|---------|------------|
| A merged pull request, and `main` at any tested commit (§ What `main` tests) | The BEAM suites on the newest OTP in the window; every other suite on the `.tool-versions` OTP |
| An edge build (`edge.yml`, the newest merge at a time) | What its pull request passed; `ci.yml`'s run of that commit may have been replaced by a newer one. It has not been tested on the older OTP |
| A nightly build | The full window, for the commit the nightly ran on (`publish-nightly` waits for `otp-window`) |
| A release | The full window, for the release commit |

The rule that keeps ADR 0125 §3.3 true (Dialyzer on every supported major before a
release claims both): a release is cut only from a commit whose full-window run is
green. `window-gate` in `release.yml` runs `bt-ci otp-window-green` (`scripts/ci/ci_tool/otp_window_green.py`), which
reads the commit's `ci.yml`, `nightly.yml` and `otp-window.yml` runs (never a pull
request's) and needs a successful job for each suite on each OTP in the window. If
any is missing, or the runs cannot be read, `otp-window` runs the window, and
`prepare`, which every other release job needs, does not run unless it is green.
A nightly failure is triaged by `ci-triage.yml`, and the issue names the OTP in the
failing job (`otp-window-dialyzer (28)`).

The suites' steps are in `.github/actions/beam-suite-{beam,runtime,dialyzer}`, called
by `ci.yml` and `otp-window.yml` alike, so there is one definition of what each runs.
Never copy the steps into a workflow.

### The Linux Rust shards (BT-6076, ADR 0159 step A)

`ci.yml`'s `test-rust` job is one matrix job of nextest shards, `test-rust (1)`
to `test-rust (N)`. Each shard checks out, downloads the `build` job's artifacts
(build once, below; before BT-6090 it built from the shared Rust cache) and runs
`just run-test-rust-shard i`, which is the run-only form of `test-rust-shard`:
the nextest partition `slice:i/N` of the archive. `slice:` deals the
filtered list round-robin, so the slow tests spread over the shards; `count:`,
which the macOS legs use, buckets per binary. `ci-ok` needs the one job id
`test-rust`, so a failed or skipped shard fails it as the single job did, and no
branch-protection rule changes.

- **The count** is the `test-rust` row's `shards` in `scripts/ci/ci-table.toml`, one
  number (BT-6086). The `Justfile`'s `linux_rust_shards` reads it, and the matrix is
  built from it by the `changes` job, so none of them can differ.
- **Every test runs once.** `just check-rust-linux-partition` (shard 2) lists the
  unsharded fast tier and each `slice:i/N` shard with `cargo nextest list` and
  fails on a gap, an overlap or a stray test. It is `check-rust-partition
  FILTERSET MODE N`, the check `check-rust-platform-partition` (macOS) also uses.
- **Where the extras run.** Doctests, which nextest cannot partition, run in the
  `build-rust-tests` job, for every package. `test-integration-b` runs `just run-test-hermetic-home`
  (the archived `beamtalk-cli` test binaries, no compile): it ends before the shards do, and the check was
  a minute of the slowest one (BT-6158). Shard 2 also runs the corpus-tier fixture readers. `run-check-cli-reference` runs in the `build` job.
- **A test must not set a shard's floor.** Nextest runs one process per test, so
  the longest test bounds the fastest possible shard. The construct matrix that
  compiles through `erlc` (`generated_sources.rs`, BT-4020) was one 182-second
  test; it is now one test per payload family, from the same sources, with the
  same sampling stride counted over the whole list, and `per_family_tests!`'s
  partition test, which fails when a payload has no family test or two.
- **Where the time goes.** Each shard's job summary lists its slowest binaries and
  tests (`scripts/ci/nextest_slowest.py`, from the `platform` nextest profile's
  JUnit report). Pick the shard count from that, not from a guess; the aim is
  under five minutes of tests per shard.

### Integration jobs (ADR 0159 step A, BT-6077)

The suites that need a built stdlib and a live workspace run as two jobs, so
neither is the longest job on a pull request. Each downloads the `build` job's
artifacts (BT-6090; before that each ran its own `just build`), runs every suite
even if an earlier one failed, and dumps epmd state and workspace startup logs on failure.

| Job | Suites (recipes) |
|---|---|
| `test-integration-a` | REPL protocol (`just run-test-repl-protocol`) |
| `test-integration-b` | MCP (`just run-test-mcp`), workspace integration (`just run-test-integration`), parity (`just run-test-parity`), the CLI tests with an empty `HOME` (`just run-test-hermetic-home`), learning guide and reference pages (`just run-test-learn`) and the stdlib `///` examples (`just run-test-stdlib-docs`), these two only when the `learn` path gate is true (see Documentation Examples); on a pull request also the generated -spec attributes (`just run-dialyzer-specs`) |

Both are `needs` of `ci-ok` and carry the `changes.outputs.code` gate of the
single job they replaced; `scripts/ci/ci_tool/tests/test_ci_ok.py` checks both. The grouping is by
measured time: 5.2 and 4.9 minutes a job (median of 13 pull request runs, 2026-12-24). Locally,
`just ci` still runs every suite. Timings: see ADR 0159 decision 9.

### Build once, run only (BT-6089, ADR 0159 step B)

Every test recipe is "build, then its run-only form". The run-only form, named with a `run-`
prefix (`just run-test-bunit` for `just test-bunit`), tests the build already in the tree: it checks the build is there, fails naming what is missing when it is not, and
never calls `cargo build`, `build-stdlib` or `rebar3 compile`. The plain recipe keeps its name and
behaviour: its dependencies build, then `run-test-x` runs. There is one implementation of each
run step (`scripts/ci/just_recipes.py`).

**The artifacts.** `just pack-build [DIR]` (default `target/ci-build`) packs a finished
`just build` into three files; `just unpack-build [DIR]` puts `bins` and `beam` into a checkout.

| Artifact | Contents | Made by |
|---|---|---|
| `rust-tests.tar.zst` | the nextest archive: every test binary | `just pack-rust-tests` (also run by `pack-build`) |
| `bins.tar` | `beamtalk`, `beamtalk-compiler-port`, `beamtalk-exec`, `beamtalk-lsp`, `beamtalk-mcp` from a plain `cargo build --bins`, `target/share`, and the workspace path | `pack-build` |
| `beam.tar` | `runtime/_build`, the stdlib `ebin`, `runtime/.rebar3-compile.lock` | `pack-build` |

The tars keep symlinks and file modes (`runtime/_build` holds relative symlinks). `bins` is separate
from the nextest archive because the archive's binaries carry the dev-dependency `test` features
(the BT-4749 leak): BUnit, stdlib and the other `beamtalk` suites run the plain binary from `bins`.
`build-bins` and `unpack-build` also copy the five binaries to `target/plain/debug`, and the recipes
that run `beamtalk` (`run-test-stdlib`, `-bunit`, `-metamorphic`, `-learn`, `-stdlib-docs`, `-examples`, `run-build-examples`)
use that copy with `BEAMTALK_RUNTIME_DIR` set, so a `beamtalk` suite always runs the binary that ships.
The nextest archive is never extracted over the checkout: each run-only Rust or integration recipe
extracts it into a private directory under `target/` (removed afterwards) with the workspace path
unchanged, so the `env!` paths baked into the test binaries name the `bins` in `target/debug`.
Extracting over `target/debug` would swap those for builds with the test features on, and
`just ci` runs groups side by side that exec them (a write to a running binary fails).
`unpack-build` fails when the checkout is not at the path the build was made at, because the
test binaries have `env!("CARGO_BIN_EXE_...")` paths baked in. Every consumer unpacks `bins` and
`beam`; the Rust and integration recipes also take the archive (`BEAMTALK_RUST_ARCHIVE`, default
`target/ci-build/rust-tests.tar.zst`), which each run-only recipe extracts into a private directory itself.

**The run-only recipes** (the rows of the jobs that `need` `build` in `scripts/ci/ci-table.toml` list
exactly these; `bt-ci ci-table check` fails a row that needs `build` and names a recipe that has a
run-only form, since the plain recipe would build what the job downloaded):

| Run-only recipe | What it runs |
|---|---|
| `run-test-rust-shard N`, `run-test-rust` | the fast tier from the archive, `slice:N/M` or whole. No doctests |
| `run-test-corpus`, `run-test-cli-slow`, `run-test-fixture-readers`, `run-check-slow-cli-tier`, `run-check-rust-linux-partition` | the same archive with the other filtersets (or a listing) |
| `run-test-hermetic-home` | the archived `beamtalk-cli` lib and bin tests, run by nextest (profile `hermetic-home`: a stalled test is named and terminated after 300 s) with `HOME` at an empty directory; no recompile |
| `run-test-repl-protocol`, `-parity`, `-integration`, `-mcp` | the archived test binary run directly with the libtest flags `cargo test` used (`--ignored`, plus `--test-threads=1` for parity, integration and MCP); one process, so one pooled workspace for parity |
| `run-test-stdlib`, `-bunit`, `-metamorphic`, `-learn`, `-stdlib-docs`, `-examples`, `run-build-examples` | the plain `beamtalk` in `target/plain/debug` (from `bins`), never the one the nextest archive extracts |
| `run-test-runtime`, `run-test-runtime-one-node` | EUnit in node groups, or `rebar3 eunit` in one node; sets `BEAMTALK_RUN_ONLY=1`, which makes the pre-hook skip its `cargo build`. The test profile is still compiled |

**Doctests are a build step.** nextest and a directly run test binary do not run them, and `cargo test
--doc` needs the full target directory. `just test-doctests` runs them for every package (so the
integration packages too). The CI `build-rust-tests` job runs it; `test-rust-shard 1` still runs it for a local run.

**One commit throughout.** The client, the workspace node and the test binaries each carry the
commit they were built from, and the node refuses a client of another one (BT-6937). So:

- `build-rust` (and so `just build`, `build-stdlib` and every `test-*` that depends on them) ends by
  running `build-bins`, which refreshes `target/plain/debug`; `coverage-build` runs it too.
- The plain `test-rust*` and `test-cli-slow` recipes run `build-erlang` first, because some of their
  tests start a workspace node.
- `pack-rust-tests` writes the version into the archive. A run-only recipe whose archived tests talk
  to a node (`run-test-rust`, `-rust-shard`, `-cli-slow`, `-repl-protocol`, `-parity`,
  `-integration`, `-mcp`) stops before running anything when the runtime build is from another
  commit, and names the commands: `just build` and `just pack-rust-tests`. `just build` does not
  repack the archive.

**`just ci`** runs `build` and `pack-build` once, then each group's run-only recipes. The Rust group's
recipes extract the archive into their own private directory under `target/` (never over the checkout,
as above); BUnit and the rest take the plain `beamtalk` from `target/plain/debug`.
Use a run-only recipe when the build is there (after `just build`, `just ci`, or `unpack-build`);
otherwise use the plain recipe.

### The build job: build once, download everywhere (BT-6090, ADR 0159 step B)

Two jobs of `ci.yml` build, side by side, and upload three artifacts with `actions/upload-artifact`:

- `build` builds the plain binaries, the runtime and the stdlib (`just build-plain`), runs the checks that
  need their output and packs them (`just pack-plain`);
- `build-rust-tests` compiles the Rust test targets into the nextest archive (`just pack-rust-tests`) and
  runs the doctests.

They were one job until BT-6158. Compiling the test targets was most of its time, and the BEAM suites, the longest
chain of a pull request, do not use them. Locally `just build` and `just pack-build` still do both.
Every job that tests a build `needs: build`, and `build-rust-tests` too when it runs Rust test binaries. It downloads, runs `just unpack-build` and calls the run-only recipes. None of them
runs `cargo build` or `just build`.

| Artifact (name) | Used by |
|---|---|
| `build-rust-tests` (`rust-tests.tar.zst`, stored uncompressed: it is already zstd) | `test-rust`, `test-integration-a`, `test-integration-b` |
| `build-bins` (`bins.tar`) | every consumer |
| `build-beam` (`beam.tar`) | every consumer |

- **Consumers:** `test-rust`, `test-beam`, `test-runtime`, `test-integration-a`,
  `test-integration-b`. The composite action `setup-beamtalk` takes `from-build: 'true'` (and
  `build-rust-tests: 'true'` where the archive is needed) and does the download and unpack; the `beam-suite-*`
  actions take `from-build` too. `nightly.yml` and `otp-window.yml` call those actions without it and build
  as before, so a nightly leg still compiles the runtime with its own OTP.
- **One `beam`, on the oldest OTP.** The `build` job uses `.tool-versions`'s OTP, the bottom of the window
  (ADR 0125 section 3.1). A leg on a newer OTP (`otp_window`) runs those `.beam` files and compiles only its
  own EUnit test profile (`rebar3 as test compile`, about 30 s) or Dialyzer PLT. `test-beam`'s
  Dialyzer step runs `rebar3 dialyzer`, which recompiles the Erlang default profile on its OTP over the unpacked `_build`
  (an Erlang compile; no cargo).
- **Checks that moved into the build jobs**, because in a job that only downloads they would pass without
  checking anything: `verify-generated-builtins` (`just build` rewrites those files in place; downloaded, they
  equal `HEAD`) and `run-check-cli-reference` in `build`, `test-doctests` in `build-rust-tests` (every package; nextest and a bare test binary cannot
  run them). The generated -spec check compiles the stdlib itself, so it runs over the download as `just
  run-dialyzer-specs` (the `beamtalk` from `bins`): in `test-integration-b` on a pull request, in
  `test-beam`, on that leg's OTP, on a push to `main`.
- **`GIT_OPTIONAL_LOCKS=0` for the whole of `ci.yml`.** The build scripts watch `.git/index`, which `git
  status` rewrites after a checkout; the next cargo command then recompiles the CLI and everything above it
  (about 30 s). `git diff` rewrites the index even with this setting if a tracked file's time changed, so a
  generator writes a tracked file only when its content changes (`beamtalk_core::build_layout::write_if_changed`).
- **Keep their own build, on purpose:** `lint` (clippy is a different cargo invocation),
  `check-release-build` (the release profile), `test-install` and `test-cluster` (`full-env.yml`; a clean
  checkout is their point, BT-4119) and
  `corpus.yml` / `test-corpus` (corpus.yml is a separate workflow; it decides after this step).
- **Same path.** Test binaries have `env!("CARGO_BIN_EXE_...")` paths baked in, so a consumer must be at the path
  the build jobs were at. Every GitHub-hosted runner checks out to the same one; `unpack-build` records and checks it
  and fails early otherwise.
- **Least privilege.** The workflow's `contents: read` is all any of these jobs has. No secret reaches a
  consumer, and checkouts use `persist-credentials: false`. An artifact belongs to its workflow run, so a pull
  request cannot read or replace another run's build, and there is no key to go stale.
- **Retention is 2 days** (`retention-days: 2`). A run uploads 430 MB (rust-tests 351, bins 70, beam 8.6). At about 20
  merges and 2.7 pull-request runs per merge that is 54 PR runs plus 20 runs on `main`, about 32 GB a day and about 64 GB held
  (23 GB and 46 GB from pull requests alone). The repository is public,
  so artifacts are not billed.
- **Re-runs.** "Re-run all jobs" builds and uploads again (a new attempt; the proof step showed the same artifact
  name uploads fine). "Re-run failed jobs" does not re-run a build job that passed, so consumers download the first attempt's
  artifacts: that works until they expire (2 days), then the download fails and the run needs "Re-run all jobs".
- **What to do when `build` or `build-rust-tests` fails.** `ci-ok` is red on that job and its consumers are skipped (a skipped consumer
  is red in `ci-ok` as well; the verdict lists it, but the cause is the build). Read that job's log: it is a compile
  error, one of the moved checks (the generated-artifact diff, the CLI reference, a doctest) or
  an upload problem. Fix that, not the consumers. Reproduce locally with `just build` followed by the failing
  recipe (`just verify-generated-builtins`, `just run-check-cli-reference`, `just test-doctests`,
  `just pack-build`). A consumer failing at the download step means the artifacts expired: re-run all jobs.
- **macOS** (ci-platforms.yml, opt-in): see "macOS checks".

### Test timeouts (BT-6079, ADR 0159 decision 4)

A test that runs past its framework's timeout fails the pull request, even if it is correct.
Both limits sit far above a normal run because shared runners are noisy (run time varies by a
factor of two between runs of one commit); read them as a ceiling, not a budget.

| Framework | Timeout | Where |
|---|---|---|
| Rust (nextest, Linux) | 120 s: a warning at 60 s, terminate after two periods. A hit is a named `TIMEOUT` failure. One value for every Rust test. | `.config/nextest.toml` (macOS and Windows keep their own 10-minute limit; `bt_5648` keeps its own) |
| Erlang (EUnit) | 5 s per test by default. A raise, `{timeout, N, Fun}`, must be on the allowlist. | `scripts/ci/eunit-timeout-allowlist.txt`, checked by `just lint-eunit-timeouts` |
| BUnit (`TestCase`) | 30 s per test by default (BT-6080). A test past it is stopped and fails with a `test_timeout` message naming the class, the selector and the limit; the rest of the class still runs. A raise is declared in the test class: `class testTimeouts -> Dictionary => #{#testSlow => 60000}` (milliseconds, keyed by selector). | `beamtalk_test_case:run_test_method/5`; `TestCase class testTimeouts` in `stdlib/src/test_case.bt` |

A BUnit test that is a property (`forAll:check:`, ADR 0163) is the one exception to the flat 30 s. Its process announces the property to the runner, which extends that test's deadline to *cases x case limit + the 10 s shrink budget*, never past the run's property cap (`property_timeout_cap_ms` of `beamtalk_stdlib`, 30 s by default, so a pull request keeps the 30 s). The wait loop in `beamtalk_test_case:run_test_method_limited/6` is the one place that deadline is enforced and extended, and the one place the timeout `fail` entry is built. If the test is killed there, the entry names the last case, failure or shrink the property reported, with its replay token; `--format json` carries the same in `tests[].property` ([cli-json-output](../cli-json-output.md)) and the JUnit failure body carries the text. A test that announces no property keeps its own timeout.

`run-test-hermetic-home` and the other run-only recipes read the archive's metadata and never run a test binary to list it (BT-6161: a full `nextest list` executes every binary with `--list` and has no deadline, and one such run sat for 22 minutes until the job's own limit). `run-test-hermetic-home` runs its tests through nextest under the `hermetic-home` profile (`.config/nextest.toml`), so a stalled test is a named `TIMEOUT` failure after 300 s; its slowest test takes about 10 s on an idle machine and about 60 s with every core busy (300 s is 30 times the idle slowest).

The slowest BUnit tests were 6.0 s, 5.2 s and 5.0 s when the BUnit timeout landed (measured on a full
local `just test-bunit` run); every other test of the 10,882 took 1.0 s or less. 30 s is five
times the slowest, so a noisy runner (a factor of two between runs) cannot reach it. The BUnit timeout
changes what fails a pull request: a test past it is a failure, not a warning.

**Raising a BUnit timeout.** Prefer making the test faster. If it genuinely needs longer, override the
class method on the test class and name the selector:

```beamtalk
TestCase subclass: ReindexTest
  class testTimeouts -> Dictionary => #{#testFullReindex => 60000}
```

**Property cases (ADR 0163, BT-6452).** `self forAll: anArbitrary check: [...]` runs each evaluation of its
block in a fresh worker killed after it, with a per-case deadline. Both settings are per selector and read
the way `testTimeouts` is (`beamtalk_test_case:class_setting/4`): `class propertyCases` (default 100) and
`class propertyCaseLimits` (default 1,000 ms). A case past its limit fails that case, with its replay token (a hang in the Arbitrary has none).

A value that is not a positive integer is ignored. A timed-out test is killed, so its `tearDown` does
not run; the processes it linked to die with it. Each test (`setUp`, the test, `tearDown`) runs in its
own process: it does not see the caller's process dictionary (REPL session context), and a resource
`setUpOnce` creates that only its owner may write (a `protected` ETS table) cannot be written from a test. The REPL `test` op and `beamtalk test` share the
runner, so both honour it.

The slowest Rust test on a CI runner was 61 s when this landed. A Rust test that gets near 120 s
is split, not given a longer limit.

**Adding an EUnit raise.** Prefer no raise: pass a short timeout into the code under test, or
wait with `beamtalk_test_wait`. If the test really needs more than 5 s, add the `{timeout, N,
Fun}` and add or bump one line in the allowlist:

```
eunit-timeout<TAB>runtime/apps/<app>/test/<module>.erl<TAB><N> raises: <why it needs more than 5 s>
```

The format is `banned-patterns-allowlist.txt`'s, and `N` is the module's exact number of raises
(one line per module; one reason may cover them all). The lint parses the Erlang forms, so
comments and strings do not count. A new raise fails it, and so does an entry that lists more
than the module has: lower the count or delete the line when a raise goes. The lines marked
`baseline` are the raises that existed when the list was made; shortening them is not yet done.
`just test-lint-eunit-timeouts` is the lint's self-test.

### Slowest-test summaries and budgets (BT-6080, ADR 0159 decision 4)

A timeout fails; a budget only reports. The EUnit and BUnit CI jobs print their slowest tests to the
job summary, in the format the Rust jobs use (`scripts/ci/nextest_slowest.py`; one report tool for all
three), with a row marked `over N s` when it is past its budget. A test over budget never fails the run.

| Layer | Budget | Summary step |
|---|---|---|
| EUnit test | 1 s | `Slowest EUnit tests and modules` in `.github/actions/beam-suite-runtime` (rebar3's surefire XML, via `BEAMTALK_EUNIT_SUREFIRE_DIR`) |
| EUnit module (its tests and fixtures) | 10 s | the same step |
| BUnit test | 0.5 s | `Slowest BUnit tests` in `.github/actions/beam-suite-beam` (`beamtalk test --junit PATH`) |

To see the same report locally: `just test-bunit --junit bunit.xml`, then
`python3 scripts/ci/nextest_slowest.py bunit.xml BUnit --unit class --tests 15 --test-budget 0.5`.
For EUnit, set `BEAMTALK_EUNIT_SUREFIRE_DIR` for `rebar3 eunit` and pass the directory instead.
`just test-ci-ok` runs the script's own tests.

### Pull-request time: target, budgets and job timeouts (BT-6087, ADR 0159 decision 9)

**Job timeouts change what fails a pull request.** A test job whose run passes twice its budget is
cancelled and fails by name; before this, the limits (20 to 35 minutes) were set without a measurement.
Some went down and some went up, see the table below.

A pull request that touches code should take **14 minutes** of wall-clock and **78 runner-minutes**
(median, Linux). Both numbers, the tolerance and every job's budget are in one file,
[`scripts/ci/ci-budget.toml`](../../scripts/ci/ci-budget.toml), changed by pull request.

**Reached (BT-6158).** Over the 67 full green runs of 2026-12-25 and 26 the median was 13.2 minutes (p90
15.6) and 61 runner-minutes; on 2026-12-15 it was about 20. `build` (2.4 minutes) and `build-rust-tests`
(4.7) run side by side, and most runs end with a `test-rust` shard. While a target is out of reach,
`ci-budget.toml` can carry a dated `interim_wall_clock_minutes` beside it, so that the check is red only
when something got worse; there is none now.

- **The check.** `just ci-budget` (`bt-ci ci-budget`) reads the last 20 successful pull-request runs of
  `ci.yml` through the REST API (`per_page=100&page=N`, paged explicitly) and prints the medians, the
  slowest job against its budget, and every job's median and 90th percentile. It counts a run that
  succeeded on its first attempt (a re-run's timings span two attempts) and ran `test-rust` (so a docs-only
  run is out). Wall-clock is the run's start to its last update, so it includes time spent waiting for a
  runner; runner-minutes are the sum of the jobs' durations. Below the wall-clock it prints its two parts: how long
  the jobs that set it waited for a runner, and the rest. Only the rest says whether the tests or the build got slower. `ci-budget.yml` (its own workflow, so a red Nightly means the build or tests broke) runs it once a day and writes the
  table to the job summary. It exits 1 when either median is more than 10% over target (the wall-clock one over the interim target
  while there is one), and `ci-triage.yml`
  files an issue for the failed CI Budget run, as it does for any other. It is **not** a required check, not a
  `needs` of `ci-ok` and not a gate of `publish-nightly`: one run is too noisy to block on, and the check
  reports a trend.
- **The timeouts.** A job marked `timeout = "2x"` in the file has `timeout-minutes` equal to twice its
  budget in `ci.yml`; `ci_tool/tests/test_ci_budget.py` fails when they differ, when a `test-*` job is not
  `2x`, or when a job has no budget. A `generous` job keeps a limit that is not derived from its budget:
  the ones that build cold (`check-release-build` and `core-diff-modes`; a `Cargo.toml` change misses the Rust
  cache), the test jobs whose sample holds no cold-cache run (`test-desktop`), `test-beam`, whose two steps have
  limits of their own (12 minutes for the suites, 20 for Dialyzer; each says why in a `reason` line, and the
  test requires one), and the jobs that are not tests. The `build` job
  (BT-6090) is `generous`: a `Cargo.toml` change misses the Rust cache and it builds cold.
- **How a budget was chosen.** `max(ceil(1.25 x p90), 5)` minutes, from the job's durations over 28
  successful first-attempt runs that touched code (2026-12-13, the job layout of that day). A budget sits
  above the busiest runs seen, not above the median, so a loaded day does not fail a pull request. Queue
  time is not in a job's duration. The measurements are in the pull request that added the file (BT-6087).
  **BT-6090 re-budgeted the jobs that now download the build** (`test-rust`, `test-runtime`, `test-beam`,
  `test-integration-a`, `test-integration-b`) from one run, and BT-6272 the core-diff jobs. **BT-6158
  re-derived all of them with the formula above** from the last 20 first-attempt runs of 2026-12-15 (the
  core-diff jobs have 5: path-gated).

The values below are `scripts/ci/ci-budget.toml` and `ci.yml`'s `timeout-minutes` as of BT-6158; the file
is the source of truth.

| Job | Budget | `timeout-minutes` | Basis |
|---|---|---|---|
| `test-rust` (per shard) | 7 | 14 | p90 5.5, 80 legs; was 10 / 20 (BT-6090, provisional) and 16 / 32 with a build per shard (p90 12.8) |
| `test-runtime` | 10 | 20 | p90 7.5, 13 runs (BT-6084: EUnit in node groups); was 15 / 30 in one node |
| `test-beam` | 8 | 35 (`generous`: steps of 12 and, for a cold PLT, 20) | p90 5.8 with Dialyzer, 13 runs; two jobs until 2026-12-24 |
| `test-integration-a` | 10 | 20 | p90 9.6 until 2026-12-24; provisional: an estimated 7.4 without the learning guide and stdlib examples, which moved to `-b` (BT-6158) |
| `test-integration-b` | 8 | 16 | provisional: a p90 of 7.1 with them and the hermetic-home check, 259 runs of 2026-12-27 to 29 |
| `test-desktop` | 5 | 30, kept (`generous`: a cold Tauri build) | p90 4.3 |
| `core-diff-modes` | 13 | 30, kept (`generous`: a cold build) | p90 9.7, 3 runs; four jobs until 2026-12-24 |
| `test-corpus` | 15 | 30 | not measured (a PR runs it only with `ci:corpus`): half the timeout |
| `build` | 12 | 40 (`generous`) | ADR estimate 7 to 10 min warm |

**When the check fails.** The two medians are over target; the job summary names the slowest jobs. Read
the per-job table: a job over its budget is the first suspect, and the slowest-test summaries (above)
name the tests. Then either fix the cause (split the job, move a test to a cheaper layer, see the ADR's
test pyramid) or, when the target itself is wrong for the suite as it now is, change the number in
`ci-budget.toml` in a pull request that says why. Do not raise a `timeout-minutes` on its own: change the budget
and the timeout together, so the file and the workflow agree. Re-measure the budgets after each ADR 0159 step
(`just ci-budget --runs 40`, then read the per-job p90). Wall-clock includes runner queue time, so
a day with many open pull requests reads slower than the suite is: compare the report's `without waiting` line with
the target first. When that is under it, no job needs work; too many jobs wanted a runner at once.

### The CI tool (`bt-ci`)

The logic that decides which jobs run and whether a workflow is consistent lives in one
Python package, `scripts/ci/ci_tool`, run as `python3 scripts/ci/bt-ci <subcommand>`
(BT-6054). It is Python rather than a Rust `xtask` because Python is already a hard CI
dependency (the `changes` job and `ci-ok` run before any Rust build, and most of
`scripts/ci` is Python), so a gating check needs no compile and no cache. The package is
fully type-annotated (`python3 -m mypy --strict ci_tool --exclude ci_tool/tests`).

| Subcommand | What it does | Replaced |
|---|---|---|
| `bt-ci ci-ok verdict ci.yml` / `bt-ci ci-ok check [ci.yml]` | the `ci-ok` verdict from `$NEEDS` (which skips count as green) and the structural check that `ci-ok` needs every job and every job is gated | `ci_ok.py` |
| `bt-ci code-filter [ci.yml]` | prints `true` when a changed path (stdin) is code for `ci.yml` | `ci_code_filter.py`, `path_filter.py` |
| `bt-ci promote-verify verify\|waiver-payload\|recheck\|file-bug` | verifies a release candidate before `promote.yml` promotes it (`just test-promote-verify`) | `promote_verify.py` |
| `bt-ci prune-nightly-images --owner OWNER --package NAME [--keep N]` | deletes all but the newest nightly IDE images from ghcr; `liveview-docker.yml` runs it after a nightly push (BT-7006) | (new) |
| `bt-ci prune-dev-images --owner OWNER --package NAME [--days N]` | deletes the images of the tools older than 92 days from ghcr, except `latest`; `dev-image.yml` runs it after a push ([dev-image.md](dev-image.md), BT-7273) | (new) |
| `bt-ci rolling-not-older --repo OWNER/NAME --tag TAG --sha SHA` | the commit is not older than the one the rolling tag has now; `edge.yml` and `nightly.yml` run it in the step that publishes (BT-7043) | (new) |
| `bt-ci version-ahead --repo OWNER/NAME` | `VERSION` is strictly ahead of every published release; `nightly.yml` and `edge.yml` run it before publishing (`just test-version-ahead`) | `check_version_ahead.py` |
| `bt-ci otp-window-green REPO SHA` | the commit passed the three BEAM suites on every OTP in `otp-support.toml`; `release.yml`'s `window-gate` runs it | `otp_window_green.py` |
| `bt-ci ci-recipes` | `just ci` runs what `ci.yml` runs (`ci-recipes.toml`; `just check-ci-recipes`) | `check_ci_recipes.py` |
| `bt-ci dependabot` | every composite action directory is listed in `dependabot.yml` | `check_dependabot.py` |
| `bt-ci nextest-partition FULL SHARD...` | sharded nextest runs cover every test exactly once (`just check-rust-platform-partition`) | `check_nextest_partition.py` |
| `bt-ci workflow-paths [root]` | every `paths:` / `matches` literal in a workflow names a tracked file (`just test-workflow-paths`) | `check_workflow_paths.py` |
| `bt-ci ci-budget [--runs N]` | the median wall-clock and runner-minutes of recent pull-request runs against the target (`just ci-budget`; `just test-ci-ok` runs its tests); `ci-budget.yml` runs it daily | new (BT-6087) |
| `bt-ci ci-table shards\|count\|gates\|match\|check` | the reader of `scripts/ci/ci-table.toml` (BT-6086): shard matrices, path gates, and the check that the table agrees with the workflows | the `matches` shell in `changes`, `ci-changed`'s pattern arrays, `linux_rust_shards` |
| `bt-ci issues tracker\|labels\|show` | where our issues are (`.github/issue-tracker.json`), the labels a repository needs, and whether work on an issue of GitHub may start ([issues.md](issues.md)) | (new, BT-7559) |
| `bt-ci triage prompt\|schema\|known\|read\|reproduce\|split\|file` | what `ci-triage.yml` and `fuzz-triage.yml` need when our issues are on GitHub: what the agent reads, what may be public, and the filing | (new, BT-7559) |
| `bt-ci cache-keys [root]` | every cache `restore-keys` entry is a prefix of its `key` (`just test-cache-keys`) | `check_cache_keys.py` |

Code every subcommand needs is in `ci_tool/core.py` once: the repo root, the `gh api` HTTP-status parser, the exit codes
(`EXIT_OK` 0, `EXIT_FAIL` 1, `EXIT_USAGE` 2), `out`/`err`, workflow discovery and YAML
loading, the tracked-file list and the changed-file list. A new gating check is a module
with `add_arguments` and `run` registered in `ci_tool/cli.py`; do not add a standalone script.
A job that runs `bt-ci` after a sparse checkout must list `scripts/ci/bt-ci` and `scripts/ci/ci_tool/`, and importing
`ci_tool` must read nothing outside the package and need no third-party module (PyYAML loads on first use);
`ci_tool/tests/test_sparse_checkout.py` enforces both.

Tests are in `scripts/ci/ci_tool/tests/` (`just test-ci-ok`). Each module has unit tests with explicit
expected values; the command-level ones (`*Command`, `RealGates`, `CommandTest`) run `bt-ci <subcommand>`
or the module's `main` on the inputs under `fixtures/` and assert the exit code, stdout and stderr as
literals. They replaced the golden recordings of the shell scripts the tool took over (BT-6342): do not
add a snapshot file, write the expected value in the test.

### What stays in `scripts/ci`

`ci_tool` hosts the gating logic that is Python. Everything else in `scripts/ci` stays, for the
reason in its row. `ci_tool/tests/test_inventory.py` fails when an entry is not named here, so this
list cannot go stale. Counts of tracked top-level entries: 99 before BT-6054, 80 after its last batch.

| Entry | Why it stays |
|---|---|
| `bt-ci`, `ci_tool` | the tool |
| `test_merge_queue.py`, `test_ci_platforms.py`, `test_dependabot_auto.py`, `test_release_installer.py`, `test_rust_cache_rule.py` | tests that pin the shape of the workflow files (jobs, `needs`, shards, permissions), not scripts; `just test-ci-ok` runs them |
| `os_tests.py`, `test_os_tests.py` | the body of `just test-os-dependent` (BT-6879), a file of its own so that `[gate.os_dependent]` can name it; the test fails when an OS-dependent test file is in neither the gate nor its exceptions |
| `test_lint_workaround_comments.py` | a tracking issue in `lint-workaround-comments.sh` is `BT-1234` or an issue of one of our repositories on GitHub (BT-7559); `just test-ci-ok` runs it |
| `just_recipes.py`, `test_just_recipes.py` | the Justfile's recipe bodies (BT-6048), called by recipes; they run commands and decide nothing |
| `nextest_slowest.py`, `test_nextest_slowest.py`, `threading-mode-histogram.py`, `test_threading_mode_histogram.py`, `vs_elixir_nightly.py`, `test_vs_elixir_nightly.py` | reports for a job summary (a budget is reported, not enforced); no verdict |
| `package_release.py`, `test_package_release.py` | the logic of the reusable `package-release.yml` (version-change detection, tag check, registry entry writer; BT-6218); the tests pin it, the workflow's shape and a fixture shared with `publish.rs`; `just test-ci-ok` runs them |
| `package_deps_bump.py`, `test_package_deps_bump.py` | the script behind the reusable `package-deps-bump.yml` workflow (BT-6217): it runs in a package repo's job, not in this repo's CI, and is tested against a fixture project with a fake runner |
| `claude_review_ranges.py`, `test_claude_review_ranges.py` | the diffs `claude-review.yml` gives the reviewer (BT-6861); one file with no imports from `ci_tool`, because the package repositories carry copies of that workflow; `just test-ci-ok` runs the tests |
| `dump_if_hung.py`, `test_dump_if_hung.py` | runs a command and, if it is still running after a limit, prints what its processes wait for and fails; `check-rust-partition.sh` lists a nextest archive with it |
| `core-diff.just`, `core_diff_normalise.py`, `test_core_diff_normalise.py` | the recipes of the corpus `.core` diff, imported by the Justfile, and its data normaliser |
| `check-lint-parity.py`, `check-pins.py`, `check_docs_refs.py`, `check_env_docs.py`, `lint-unchecked-params.py`, `unchecked-reason-spellings.txt`, `check_long_lines.py`, `check_adr_status.py`, `test_check_adr_status.py`, `lint_retired_syntax.py`, `test_lint_retired_syntax.py`, `lint_duplicate_tests.py`, `test_lint_duplicate_tests.py`, `check_generated.py`, `test_check_generated.py`, `check_release_binaries.py`, `test_check_release_binaries.py` | lints of repository content (lint levels, tool pins, `long-line` findings in the stdlib and examples, doc references, environment variables, ADR status against the ADR index, retired Beamtalk syntax in docs, tests with identical bodies, files with a `GENERATED` header against their generator, the installer's binary list against `release-binaries.txt`; `unchecked-reason-spellings.txt` is the fixture the unchecked lint and the formatter's doc reflow both read). They read no workflow and decide no job or release, so they are outside the gating group; a candidate for a later port |
| `corpus-gate.sh`, `slow-suites.sh`, `publish-guard.sh`, `publish-mode.sh`, `determine-version.sh`, `test-publish-guard.sh`, `test-determine-version.sh` | gating logic in bash, each with a bash test or a `test_merge_queue.py` or `test_just_recipes.py` pin. Not ported: a rewrite of the release path from bash to Python is a separate decision, so these are the open follow-ups of BT-6054 |
| `advisory-scan.sh`, `check-archive-share.sh`, `check-rust-partition.sh`, `check-stdlib-class-beams.sh`, `coverage-check-threshold.sh`, `coverage-leg-timing.sh`, `dialyzer-specs.sh`, `dump-workspace-logs.sh`, `eunit-failure-summary.sh`, `liveview-server-smoke.sh`, `liveview-workspace-test-files.sh`, `stage-installer.sh`, `test-perf-smoke.sh`, `test-wire-payloads.sh` | thin wrappers: each drives external tools (`cargo`, `rebar3`, `npm`, `mix`, `find`, `escript`, `sha256sum`) in a fixed order and holds no rule of its own; `check-rust-partition.sh` calls `bt-ci nextest-partition` |
| `findings-issue.sh` | keeps the one GitHub issue of a scheduled check (`advisory-scan.yml`, `look-check.yml`) with `gh`: opens, updates or closes it; what counts as a finding is the check's own to say |
| `smoke-package.sh` | installs the packed linux-arm64 archive with the real installer and uses it (new project, tests, workspace, release); the nightly and a release run it on the ARM runner (BT-7443) |
| `package-desktop-release.sh`, `package-liveview-release.sh`, `package-release.sh`, `publish-coverage-badge.sh`, `publish-rolling-release.sh`, `sign-macos-nested-binaries.sh`, `uat-dispatch-payload.sh`, `verify-macos-notarization.sh`, `verify-release-assets.sh`, `vscode-marketplace.sh` | release packaging and publishing: sequences of `tar`, `zip`, `gh`, `codesign`, `docker` that the release workflows call; each has a bash test below |
| `test-check-stdlib-class-beams.sh`, `test-check-tools.sh`, `test-install.sh`, `test-lint-eunit-timeouts.sh`, `test-lint-stamp.sh`, `test-liveview-version.sh`, `test-liveview-workspace-test-files.sh`, `test-publish-rolling-release.sh`, `test-refresh-edge.sh`, `test-setup-workspace.sh`, `test-sign-macos-nested-binaries.sh`, `test-uat-dispatch-payload.sh`, `test-verify-macos-notarization.sh`, `test-vscode-marketplace.sh` | bash tests of the bash scripts above; they stay with them |
| `lint-banned-patterns.sh`, `lint-compiler-made-names.sh`, `lint-coverage-skips.sh`, `lint-duplicate-erlang-modules.sh`, `lint-nlr-tuple-matches.sh`, `lint-removed-facade-names.sh`, `lint-workaround-comments.sh` | one `git grep` per rule plus an allowlist: thin wrappers around one external command |
| `eunit-isolation.escript`, `lint-binary-literal-encoding.escript`, `lint-dictionary-reads.escript`, `lint-eunit-timeouts.escript`, `lint-old-style-catch.escript`, `lint-test-hygiene.escript` | escripts that parse Erlang forms; they need Erlang (the issue excludes them) |
| `adr-status-allowlist.txt`, `banned-patterns-allowlist.txt`, `doc-skip-budget.txt` (the not-run budget of `just test-learn`, see Documentation examples), `stdlib-doc-skip-budget.txt` (the same for `just test-stdlib-docs`), `compiler-made-name-patterns.txt`, `compiler-made-names-allowlist.txt`, `docs-refs-allowlist.txt`, `duplicate-tests-allowlist.txt`, `generated-files-allowlist.txt`, `release-binaries.txt` (the one list of shipped binaries), `retired-syntax-allowlist.txt`, `eunit-timeout-allowlist.txt`, `runtime-owned-ets-tables.txt`, `test-hygiene-allowlist.txt`, `workaround-comments-allowlist.txt`, `ci-recipes.toml`, `ci-table.toml`, `ci-budget.toml`, `fixtures` | data the scripts above read |

### Duplicate tests (`just lint-duplicate-tests`, BT-6321)

`scripts/ci/lint_duplicate_tests.py` groups Rust `#[test]` functions, EUnit `*_test/0` functions
and BUnit `test*` methods by their body after comments and whitespace are stripped (a Rust
test's attributes and signature count as part of the body), and fails on a group of two or more.
Bodies under 40 normalised characters and files marked `GENERATED` are not compared. Delete
the copy, or, when the copies differ in setup (a different fixture, helper, constant or
implementation under test behind the same text), add `<lang> | <hash> | <copies> | <reason>` to
`scripts/ci/duplicate-tests-allowlist.txt`. `lint_duplicate_tests.py --list` prints every group
and its hash. An entry whose group has another number of members fails; copies are only looked for inside one crate or example project. This is about exact copies;
the same primitive covered by an EUnit test and a BUnit test is a separate matter (BT-6068).

### Opt-in CI checks

PR wall-clock is dominated by waiting for a free runner, not by job length, so
the most expensive informational or specialised checks run on a PR only when
it carries their label (BT-4609). `label-checks.yml` starts them all, and `by-label.yml` says which
label starts which workflow. Adding a label starts that label's checks, and later
pushes to a labelled PR re-run those of all its labels. The exception is `ci:corpus`, which is
the only way to see the corpus tier before a merge. There is no merge queue yet
(§ Merge queue), so the tier runs on a push to `main` and on a PR with this label,
and nowhere else.
The table says when to add each label; AGENTS.md (Opt-in CI labels) has a short form.

Also add `ci:uat` for a change to the `ssh://` transport (`cli_ssh.rs`, `beamtalk_process::ssh_run`).
With a label or without, run `just test-corpus` locally for a change that `ci:corpus` is for, and
`just test-cli-slow` for one to `cli_release.rs` or `cli_ssh.rs`.

| Label | Workflow | Runs on `main` | Add it when |
|-------|----------|----------------|-------------|
| `ci:corpus` | `corpus.yml` (Rust corpus tier, `just test-corpus`, two shards, about 33 runner-min) | Every merge | Optional. You want the result before merging: the PR changes state-threading lowering or its analysis, fixes a state-threading or `PIN-BUG` issue, or adds or changes a `*_corpus` / `*agreement*` test |
| `ci:core-diff` | `core-diff.yml` (corpus `.core` diff vs the PR base) | Never | A codegen refactor should leave generated Core Erlang unchanged |
| `core-diff:enforce` | `core-diff.yml`, failing on any diff | Never | As above, and any difference must fail the PR |
| `ci:uat` | `uat-pr.yml` (builds the linux-x86_64 bundle with `scripts/ci/package-release.sh`, uploads it, then calls beamtalk-uat's reusable `pr-gate.yml`: contracts, J2, J4 and @fast adversarial tests; J1 and J8 need a published release and do not run). Informational, never a required check (BT-5327). Also `test-cli-slow` (the slow `beamtalk-cli` end-to-end tests) of `full-env.yml`, the in-repo full-environment tier (BT-6049). Its other two jobs, `test-install` and `test-cluster`, don't run on a PR: in three days and 21 labelled runs they found nothing. Run `just test-install` or `just test-cluster` locally for a change to what they test. None is a required check | `full-env.yml`: every merge, and nightly (without `test-install`, which the nightly's per-platform legs run) | The PR changes release machinery or the launcher (packaging, installers, bundle layout, `otp-support.toml`, `uat-pr.yml` itself), the install layout, or `cli_release.rs` |
| `ci:all-platforms` | `platform-checks.yml` (macOS, desktop; `platform-check` runs `test-rust-platform` in two nextest shards, `just test-rust-platform-shard count:i/2`, and shard 1 proves with `just check-rust-platform-partition 2` that they run every test once, BT-5771, BT-6846) | Nightly (`nightly.yml` calls the same `platform-checks.yml`; `ci-platforms.yml` has no schedule of its own since BT-6051), and a push to `main` that changes `Cargo.toml`, `Cargo.lock`, `rust-toolchain.toml` or `ci-platforms.yml` (runs `platform-check` only, to warm the Rust cache, BT-5273) | The PR is platform-sensitive (paths, processes, file system) |

`label-checks.yml`, which starts `uat-pr.yml`, triggers on `pull_request`, never `pull_request_target`: it runs the
PR's own code, so it gets a read-only token and no secrets, and the uat gate is
pinned by full SHA (the same SHA in `uses:` and `uat_ref`).

The corpus tier in the merge queue (BT-5915). **Dormant: there is no merge queue
yet** (§ Merge queue). Until the queue is on, the corpus tier runs on a push to
`main` and on a PR with `ci:corpus`; what follows is the design for when it is on.
`ci.yml`'s `changes` job runs
`scripts/ci/corpus-gate.sh` over the diff from the queue entry's `base_sha` to
its test commit, which is the combined change of the entry and every entry
ahead of it, and emits `corpus`. The `test-corpus` job (two shards, the same
`.github/actions/corpus-tier` steps `corpus.yml` uses) runs in a `merge_group`
run when `corpus` is true and is skipped otherwise. It is a `needs` of `ci-ok`,
and `bt-ci ci-ok` treats its skip as legitimate because it is path-gated, so a
corpus failure blocks the merge and no label is needed. If the diff cannot be
read the gate fails closed and the tier runs. A PR run never starts
`test-corpus`; a PR sees the tier early only through the `ci:corpus` label.
`main` still runs the tier as a backstop (the newest merge at a time), and `ci-triage.yml`
files an issue for a red `main` run. Locally, `just ci-changed` runs the tier
whenever the gate matches.

Why the label is not added automatically: a PR that matches the gate is about
70% of PRs, so auto-labelling would put ~33 runner-min on every one of them, the
cost BT-4609 removed. A label added with `GITHUB_TOKEN` also does not trigger
`label-checks.yml`'s `labeled` event. The queue covers safety, so the label stays a
manual early-run option.

Cost: the queue now waits on the two corpus shards (each under its 30 minute
timeout, about 15 minutes each when run in parallel) for entries the gate
matches, in parallel with the other `ci.yml` jobs, so the entry's wall-clock
only grows when the corpus shards are slower than the rest of the suite. The
tier was already sharded in two; the first real queue runs after this change
should be recorded here.

Two cheap parts of that tier do not wait for the label (BT-5033). When a PR
touches `runtime/apps/*/test/fixtures/**` or the crates that read those fixtures
(`beamtalk-core`, `beamtalk-codegen`, `beamtalk-repl`), the `test-rust` job also
runs `just test-fixture-readers`: the `*_matches_shared_corpus`,
`*_match_the_corpus` and `*_conformance` tests, a few seconds on that job's
existing build. And the cross-language contract tests
(`runtime_export_contract_tests`, `cross_language_contract_tests` in
`beamtalk-codegen`) are ordinary fast-tier tests: they check the codegen's, the
CLI's, the release launchers' and LiveView's `workspace.ex` calls against the
runtime's exports, and the MCP, CLI and LSP expression templates against the
selectors declared in `stdlib/src`. Their LiveView half is why
`liveview-e2e.yml` need not trigger on every runtime path. On a pull request it runs only for
`editors/liveview/` (and its own files); on a push to `main` for `beamtalk_workspace` too.

`check-release-build` runs on a push to `main`, not on a pull request; `just ci` runs it locally.

The VS Code extension has its own path-gated step in `lint`, `just test-vscode` (`tsc`, Biome
lint and the whole vitest suite), triggered by `editors/vscode/**`, `beamtalk.hrl`
and the shared fixtures its tests read. A change to
`repl_op_payloads.json` therefore reaches all three readers: Rust and Erlang run
in `test-rust` and `test-runtime` on every PR, TypeScript in `lint`.

Coverage is not on the PR path at all: see § Code Coverage (`coverage.yml`,
nightly).

### The OS-dependent tests on macOS (BT-6871, BT-6879)

The `test-macos-os` job (`ci-by-path.yml`) runs `just test-os-dependent` on `macos-15`. It runs on a pull request that changes a path of `[gate.os_dependent]`
in `scripts/ci/ci-table.toml` (files, subprocesses, console, paths, the exec helper, ending a workspace node, and
their tests), and never on a push to `main`: the pull request has run it, and the
nightly runs everything on every platform. A failure makes `ci-ok` fail; a skip does not.

The same patterns are the list of what it runs (`scripts/ci/os_tests.py`):

* the EUnit modules (`*_tests.erl`) they match, in node groups as `just test-runtime` runs them;
* the `stdlib/test` BUnit files they match, copied to `stdlib/test/os_dependent_run/`
  with only the fixtures they match. A run compiles every fixture it can see, so the
  whole fixture directory would cost minutes where these cost seconds. A test that needs
  another fixture fails to compile: add the fixture to the gate;
* the Rust tests of `RUST_TESTS` in `os_tests.py`: beamtalk-exec, and the code that
  tells whether a workspace node's process is alive and ends it (BT-6944).

No job builds or tests for Windows: it is no longer supported (BT-7532, ADR 0027 Amendment 1). What is
left of its code goes before 0.12.0 (BT-7533).

Every other test runs on Linux on every pull request (`test-beam`, `test-runtime`) and
on macOS in the nightly. `test_os_tests.py` (in `just test-ci-ok`) fails when
a test file calls an operating-system API and is neither matched by the gate nor listed
with a reason in its `NOT_RUN`, or when a module marked path-sensitive is not matched.
A source file whose behaviour depends on the operating system under a name the patterns
do not match still has to be added by hand.

### macOS checks, defined once (BT-6051)

`platform-checks.yml` (a reusable workflow) holds the macOS build, platform
lint, `test-rust-platform`, surface-drift check, the path-confinement EUnit subset and
the desktop crate tests. macOS is two jobs, because one job did not fit the
45-minute step limit (BT-5771): each builds and runs half the
tests, shard 2 also lints, and shard 1 runs the doctests, the EUnit and drift steps and
the partition proof. `by-label.yml` calls it for a PR with `ci:all-platforms`, `ci-platforms.yml` for
a dispatch and a cache-warming push to `main`; `nightly.yml` calls it every night.
`ci-platforms.yml` no longer has its own schedule, which ran the same job a second
time. In the nightly call `runtime-paths` is off: the nightly `macos (erlang)`
job runs the whole `test-runtime`, which contains those modules.

`nightly.yml` keeps what no PR-time workflow runs on macOS: the stdlib,
BUnit, runtime, integration, MCP and REPL-protocol suites, the bench and perf smoke
runs, the distribution builds and smoke tests. It dropped `just test-rust` on
macOS: `platform-checks` runs `test-rust-platform`, which is the same set
minus the `beamtalk-codegen` and `beamtalk-repl` tests (platform-independent, run on
Linux by `test-rust` and `test-corpus`) and plus the slow `beamtalk-cli` tier.
`platform-checks` gates `publish-nightly`, as the Rust tests it replaces did.

### Merge queue

**Status: not active.** `main` has no merge queue. A personal account cannot have
one. The queue is off until the repositories move to the `beamtalk-lang`
organization (BT-6069). A PR merges today on `ci-ok` and `Claude BeamTalk Review`
alone, with the BEAM suites on one OTP, and the corpus tier is first seen on
`main`, or earlier on a PR with the `ci:corpus` label.

The queue pieces are dormant, not deleted: the `merge_group` trigger and the
queue-only `test-corpus` job in `ci.yml`, `scripts/ci/corpus-gate.sh`,
`claude-review-queue.yml` and `scripts/ci/test_merge_queue.py`. They are tested
and have never run. What turns the queue on is the last issue in the ADR 0159
epic (phase 11): once the organization move is done, enable the queue for
`main` with `ci-ok` and `Claude BeamTalk Review` as its checks, and correct this
section. Everything below describes the queue as designed, for that day.

`main` is to be merged through a GitHub merge queue (BT-5247). Two PRs can each be
green against their own base and still break `main` together (BT-5232 and
BT-5154 did this on 2026-11-25). The queue catches that: it builds a test
commit of each queued PR on top of `main` and every PR ahead of it, runs the
required checks on that commit (the `merge_group` event), and merges only if
they pass.

**Merging a PR.** Enable auto-merge (squash) on the PR, from the PR page or
with `gh pr merge <PR> --squash --auto`. When the PR's required checks are green it
joins the queue, and GitHub merges it when the queue run passes. Don't merge
directly: with the queue on, the merge button adds the PR to the queue instead.
If the queue run fails, GitHub removes the PR from the queue; fix it, push, and
it re-queues while auto-merge is still on.

**Required checks** (Settings → Rules or Branches → `main`):

| Check | Workflow | On `merge_group` |
|-------|----------|------------------|
| `ci-ok` | `ci.yml` | The full Linux suite: every path gate true, every OTP in the window (a push to `main` runs the newest only, see § The OTP window). Not the corpus tier: `corpus.yml` runs on `main` after the merge, and the queue run has only its fixture-reader subset |
| `Claude BeamTalk Review` | `claude-review.yml` on the PR; `claude-review-queue.yml` on `merge_group` | Reports a pass without reviewing: the review already ran on the PR |

No other check may be required. The other workflows a PR starts
(`label-checks.yml` and the LiveView ones) are
label-gated or path-filtered, so they don't run on every PR. A required check
that never starts stays pending, and the queue stalls.
`scripts/ci/test_merge_queue.py` (run by `just test-ci-ok`) lists them with the
reason for each. Adding a workflow that runs on `pull_request` fails that test
until the workflow either gets a `merge_group` trigger or is added to that list.

**Dependabot PRs (BT-5254).** `dependabot-auto.yml` approves a dependabot PR and
enables squash auto-merge when every updated dependency is a patch or minor bump
(read by `dependabot/fetch-metadata`); the merge queue then takes it once `ci-ok`
is green. Majors, and anything without a semver type, are left for the weekly
fold-in session. `Claude BeamTalk Review` needs no stand-in: `claude-review.yml`
skips dependabot, and GitHub counts a skipped job as a passing required check.
The workflow runs on `pull_request` (GitHub blocks `pull_request_target` on public
repositories by default) and raises the token to write only in its job; it never
checks out or runs PR code, and it runs only when both the PR author and the event's
actor are `dependabot[bot]`. Because `main` no longer requires up-to-date branches, there is
no branch-updater job. Two repo settings are needed: Settings → Actions → General →
"Allow GitHub Actions to create and approve pull requests", and Settings →
General → "Allow auto-merge". `ci-ok` is the only gate on a bump, so a 0.x minor
or a GitHub Actions bump merges once CI is green. To check it, wait for
the next Monday dependabot PR (or comment `@dependabot recreate` on one): a
patch/minor PR gets an approval from `github-actions[bot]` and auto-merge enabled;
a major PR gets neither. `scripts/ci/test_dependabot_auto.py` pins the rest.

**Batch size.** 2–4 PRs per queue run (*Maximum pull requests to build*), with
*Minimum pull requests to merge* at 1. A larger batch saves runner time but a
failure costs every PR in it a re-run. A queue run is the full suite, as long as
a run on `main`, so a batch of a few keeps the queue moving.

The queue's "Claude BeamTalk Review" comes from its own workflow,
`claude-review-queue.yml` (`merge_group` only, no permissions). It isn't a
second job in `claude-review.yml`, for two reasons. claude-code-action refuses
to review a PR that edits the workflow invoking it. And a same-named job
skipped on `pull_request` would put a skipped check next to the running review,
which branch protection can count as a pass.

A queue run is keyed on its own commit in the `concurrency:` groups, so it is
never cancelled by another queue entry or by a PR run.
`main` still runs `ci.yml` and `corpus.yml` after a merge: the queue does not
replace that run. A failed queue run files no issue: `ci-triage.yml` triages
only runs whose head branch is `main`, and a queue run's branch is
`gh-readonly-queue/main/…`.

### Testing Pyramid

The test suite follows a proper testing pyramid after [ADR 0014](../ADR/0014-beamtalk-test-framework.md).
Layer counts grow continuously as the language and stdlib grow — each layer's
section above gives a command to derive its current count rather than a
number that goes stale. Shape and relative speed are stable and shown below:

```
            ╱╲
           ╱  ╲        E2E Tests (many files)
          ╱    ╲       REPL/workspace integration — slow (~50s)
         ╱──────╲
        ╱        ╲     BUnit Tests (most files, growing fastest)
       ╱          ╲    Language feature tests — fast (`just test-bunit`)
      ╱────────────╲
     ╱              ╲  Stdlib Tests (13 files, fixed by design)
    ╱                ╲ Bootstrap expression tests — fast (~14s)
   ╱──────────────────╲
  ╱                    ╲ Rust + Erlang Unit Tests (most tests overall)
 ╱                      ╲ Parser, codegen, runtime modules — fast (~10s)
╱────────────────────────╲
```

| Layer | Count (derive with) | Speed | What it tests |
|-------|----------------------|-------|----------------|
| Rust unit tests | `grep -r '#\[test\]' crates --include='*.rs' \| wc -l` | ~5s | Parser, AST, codegen |
| Erlang unit tests | `grep -rE '_test\(\)\s*->\|_test_\(\)\s*->' runtime/apps --include='*_tests.erl' \| wc -l` (all 4 apps; "Erlang Runtime Unit Tests" above covers `beamtalk_runtime` only) | ~3s | Runtime, primitives, object system |
| Compiler snapshots | `find test-package-compiler/cases -mindepth 1 -maxdepth 1 -type d \| wc -l` cases (×4 generated tests each) | ~2s | Codegen output stability |
| **Stdlib tests** | **`find stdlib/bootstrap-test -name '*.btscript' \| wc -l` (13 files, fixed by design)** | **~14s** | **Bootstrap primitives (expression tests)** |
| **BUnit tests** | **`find stdlib/test -maxdepth 1 -name '*.bt' \| wc -l`** | **—** | **Language features (TestCase classes)** |
| E2E tests | `find tests/repl-protocol/cases -name '*.btscript' \| wc -l` | ~50s | REPL/workspace integration |

### Acceptance gate (beamtalk-uat)

[beamtalk-uat](https://github.com/jamesc/beamtalk-uat) is the external acceptance gate
([ADR 0154](../ADR/0154-uat-external-acceptance-gate-for-full-environments.md)). Every
suite above builds from the commit it tests and asks "is the code right?". uat installs
the **published** bundle and asks "does the shipped thing work for a user?".

**The user-only rule (ADR 0154 § 1).** A uat test may use only what a user has: the
bundle for its target installed the documented way (`install.sh`), an Erlang/OTP the user installs themselves within `otp-support.toml`'s
window, the IDE archive, `.vsix` and image, the public registry and package
repositories, documented commands, flags and environment variables, and the OS's own
tools. It never checks out beamtalk source, sets an undocumented variable or calls an
internal function. A test that needs one is a finding (a `docs` Bug or a missing
feature), not a reason to reach into the repo.

**What it tests** (ADR 0154 § 5–§ 8):

- **Layer 1 contracts:** one file per CLI command: flags, exit codes, stream routing,
  file-system effects and Zod-validated `--format json`.
- **Journeys:** J1 install, J2 project lifecycle, J3 an app on a registry package,
  J4 releases (including TLS), J5 clusters, J6 live development (REPL, MCP, LSP),
  J7 the LiveView IDE, J8 upgrades, J10 workspaces, and **J9 downstream canaries**:
  every package in the [registry index](https://github.com/jamesc/beamtalk-registry),
  beamtalk-http included, built and tested at its latest tag and default branch, once
  as a consumer and once with `--warnings-as-errors`.
- **Adversarial:** path traversal, injection, signals and atomic writes, locks,
  concurrency and hot reload, exhaustion and corrupt state, and a malicious registry.
- **User-level performance:** see [benchmarks.md](benchmarks.md#where-benchmarks-live).

J9, J3 and the malicious-registry tests run third-party code, so they run only in
uat's isolated `j9.yml` jobs (no token permissions, no secrets).

**When it runs:**

| Run | Toolchain | What | Result |
|-----|-----------|------|--------|
| `edge-fast.yml` | each edge publish (a newer edge cancels the run in flight) | the `@fast` set (contracts, J1, J2, J4) on linux | uat's Actions run |
| `edge-hourly.yml` | the latest edge, hourly, only if edge moved | J9 (linux, 4 shards), J3, J6 | `uat/edge/<version>` status on the merged commit |
| `edge-hourly-macos.yml` | the latest macOS edge build, hourly, only if it changed | the `@fast` set on macos-arm64 | uat's Actions run |
| `gate.yml` nightly | the nightly | every layer on every target; J9 on linux | `uat/nightly/<version>` status |
| `gate.yml` release candidate | the candidate | every layer on every target; J9 on linux | `uat/release/<version>` status and the `uat-gate` dispatch that `promote.yml` acts on |
| `gate.yml` weekly | `latest` | the gate again; J9 on every target (linux, both macOS) | uat's Actions run |
| `post-promotion.yml` | the release `promote.yml` just made `latest` | J1 unflagged, the documented install, on every target | a priority-2 Bug on a red |
| `uat-pr.yml` (here, `ci:uat` label) | the PR's linux bundle | contracts, J2, J4, `@fast` adversarial | an informational check on the PR |

**Where results appear.** On beamtalk commits, as `uat/<channel>/<version>` commit
statuses (display only, except that a release candidate's result gates promotion). A
red is triaged by uat's `triage.yml`, which files a Linear `BT` Bug by failure class
(`toolchain`, `performance`, `security`, `docs`), or files in the package's own repo
for a J9 `downstream` red with a `BT` Bug linking it. `harness` reds are uat issues.
Only `blocking` tests count toward a result; `incubating` and `advisory` reds are
filed but never block. One exception: a release candidate whose private security
tests did not run is a `failure`, whatever their status (ADR 0154, amendment of
2026-12-26, BT-7006).

**How it relates to the in-repo suites.** The in-repo suites stay the place to pin a
behaviour precisely and fast, before merge. uat does not re-assert at finer grain what
a fast in-repo test already pins. It covers what lies between the source tree and the
user: packaging and `install.sh`, the archive layout, the user's own OTP, release-build
settings, the registry index, the separately released IDE and editor extension, and
the satellite packages' own builds. A uat red that an in-repo test could have caught
should come with that in-repo test in the fix.

#### What belongs in-repo and what belongs in uat (BT-6049)

An in-repo end-to-end test (one that builds a release, installs a bundle, boots a
node or a cluster, or drives a browser) is a second copy of a uat journey unless it
earns its place. The rule for where a check lives:

| | In-repo (per PR) | uat |
|---|---|---|
| **Runs on** | The PR's own commit, a dev build, before merge | The published bytes (bundle, archive, image), after a publish |
| **Is** | Fast (seconds), and internal: a compiler or runtime invariant only the source tree can see; argument parsing and exit codes; a precise regression repro of a bug uat found | A full environment: the installer, the user's own OTP, several hosts or nodes, a browser, Docker |
| **Examples** | ThreadedIr, codegen shape, corpus, snapshot, metamorphic, fuzz, proptest and EUnit suites; `crates/beamtalk-cli/tests/cli/` checks that fail before any build | J1 install, J2 library, J4 release, J5 cluster, J7 LiveView, J8 upgrade, the CLI contracts |

Applying it to an in-repo end-to-end test:

1. **Delete** it only when a named uat test asserts the same behaviour, assertion for
   assertion, and the in-repo test is not cheap. Cite that uat test in the PR.
2. **Demote** it when uat asserts only part of it, or you are unsure. The test and
   every assertion stay unchanged; it moves out of the per-PR fast tier to a tier that
   runs on `main`, nightly or with a label. A demoted test is never weakened.
3. **Keep** it when it is cheap (argument parsing, exit codes, a refusal message,
   anything that runs in seconds), or when uat has no test of that behaviour.
4. A kept or demoted assertion that uat lacks but should have is a gap. File it
   against beamtalk-uat; do not drop it silently, and do not delete the in-repo test
   until the uat test exists.

A job that needs a full environment (`test-install`, `test-cluster`) follows the
same rule: it runs on `main` and nightly (`full-env.yml`), not on a PR, and is not a required check. A demoted `beamtalk-cli` test is listed by
name in `slow_cli_test_names` in the Justfile; the fast tier excludes that set,
`just test-cli-slow` runs it, `full-env.yml` runs it on `main`, nightly and `ci:uat`, and
the macOS legs (`ci:all-platforms`, nightly) still run it. A name that matches
no test fails `just check-slow-cli-tier`.

#### Package suites owned by other repos

**Network-dependent tests:** Package suites owned by other repos must not reach the public internet by default — a default `beamtalk test` run has to stay hermetic, or runner network noise reds J9 on an unrelated compiler change. `beamtalk-http`'s one live-network case (`HTTPTest>>testHttpsGetReturnsOkStatus`) is opt-in, gated behind the `BEAMTALK_HTTP_LIVE_NETWORK_TESTS` env var and skipped by default (BT-3191); J9 does not set it. (The from-source `cross-repo.yml` that once built beamtalk-http on every push to main was retired in favour of J9, BT-5312.)

---

## Test Organization Conventions

### Naming
- Rust tests: `test_descriptive_name` or `fn feature_behavior_context()`
- EUnit tests: `descriptive_name_test()` (EUnit auto-discovers `*_test` functions)
- Snapshot test cases: `snake_case` directory names

### File Structure
```
crates/beamtalk-core/src/source_analysis/
└── lexer.rs            # Code, and its tests in the same file (#[cfg(test)] mod tests)

runtime/apps/beamtalk_runtime/test/
├── beamtalk_actor_tests.erl      # Tests for beamtalk_actor.erl
├── test_counter.erl              # Test fixture actor
└── ...
```

### Serial Test Locks

Tests that manipulate process-global state (environment variables, current working directory, shared filesystem state) must use named `serial_test` locks to prevent conflicts while allowing parallelism between non-conflicting tests.

**Lock naming guidelines:**

| Lock Name | Use When | Example |
|-----------|----------|---------|
| `e2e` | Full E2E test with escript compilation | `crates/beamtalk-cli/tests/repl_protocol.rs` |
| `workspace_integration` | Tests that start or stop a real workspace node | `crates/beamtalk-cli/src/commands/workspace/mod.rs` |
| `env_var` | Modifying environment variables | `std::env::set_var`, `std::env::remove_var` |
| `cwd` | Changing current working directory | `std::env::set_current_dir` |
| `color` | Changing the process-wide colour setting | `crates/beamtalk-cli/src/commands/repl/color.rs` |

These are the most used names; others exist for one piece of shared state each
(`dependency_class_cache`, `beamtalk_cache_env`, ...). List them with
`grep -rhoE 'serial\([a-z0-9_]+\)' crates | sort | uniq -c`.

**Why named locks?**

Previously, all serialized tests used `#[serial_test::serial]`, which serialized *all* marked tests together. This reduced parallelism unnecessarily. For example, tests that manipulated environment variables would serialize with tests that changed the working directory, even though these operations don't conflict.

Named locks (e.g., `#[serial(env_var)]`) only serialize tests that actually conflict with each other. Tests in different groups can run in parallel, reducing CI time.

**Example:**

```rust
use serial_test::serial;

/// Uses `#[serial(env_var)]` because it modifies the `BEAMTALK_RUNTIME_DIR`
/// environment variable, which is process-global state.
#[test]
#[serial(env_var)]
fn test_env_modification() {
    unsafe { std::env::set_var("BEAMTALK_RUNTIME_DIR", std::env::temp_dir()) };
    // ... test code ...
    unsafe { std::env::remove_var("BEAMTALK_RUNTIME_DIR") };
}

/// Uses `#[serial(cwd)]` because it changes the current working directory
/// (process-global state) using `std::env::set_current_dir`.
#[test]
#[serial(cwd)]
fn test_directory_change() {
    let original = std::env::current_dir().unwrap();
    std::env::set_current_dir(std::env::temp_dir()).unwrap();
    // ... test code ...
    std::env::set_current_dir(original).unwrap();
}

// These two tests can run in parallel because they use different locks
```

**Guidelines for adding new serial tests:**

1. **Always use a named lock** - Never use unnamed `#[serial]`
2. **Document why** - Add a doc comment explaining what global state is being manipulated
3. **Choose the right lock** - If manipulating a new type of global state, create a new lock name
4. **Keep locks focused** - Don't overload a lock name; create specific locks for specific conflicts

See [BT-115](https://linear.app/beamtalk/issue/BT-115) for the implementation details of the named lock system.

### Registry Cache Isolation

A `beamtalk-cli` unit test that resolves against a git-backed registry (usually a throwaway `file://` repo) must create a `registry::test_support::IsolatedRegistryCache` first. It points the registry cache at a per-test temp directory, removed on drop, instead of the real `~/.beamtalk/registry/`, where each temp registry URL would otherwise leave a cache directory behind for good. `ensure_index` panics under `cfg(test)` when a test reaches a git registry without one, so a missing guard fails the test. The override is thread-local, so these tests need no `#[serial(env_var)]`; a test that resolves on threads it spawns calls `cache.enter()` on each of them. Subprocess tests built on `cli_common::beamtalk()` get the same isolation through `BEAMTALK_REGISTRY_CACHE_DIR` ([BT-3900](https://linear.app/beamtalk/issue/BT-3900)).

### Test Fixtures

**BUnit fixtures (Smalltalk image model):** Place fixture `.bt` files in `stdlib/test/fixtures/`. These are automatically compiled and available to all BUnit test files — no `@load` directives needed. Just use the fixture class name directly in your test methods. This mirrors the Smalltalk approach where all classes exist in the running image.

```text
stdlib/test/fixtures/
├── counter.bt            # Counter actor
├── typed_counter.bt      # Typed actor with Integer state
├── typed_account.bt      # Typed actor with Integer + String state
├── math_helper.bt        # Value type with recursion helpers
└── ...                   # grows continuously; `find stdlib/test/fixtures -maxdepth 1 -name '*.bt' | wc -l`
```

**Erlang fixtures:** `test_*.erl` in `runtime/apps/beamtalk_runtime/test/` for reusable actors.

**Compiler fixtures:** `test-package-compiler/cases/*/main.bt` for compiler test inputs.

---

## Adding New Tests

### Adding a Rust Unit Test

Add to the existing `#[cfg(test)]` module in the source file:

```rust
#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn my_new_test() {
        // ...
    }
}
```

### Adding a Compiler Snapshot Test

1. Create `test-package-compiler/cases/my_feature/main.bt`
2. Run `cargo test -p test-package-compiler`
3. Review with `cargo insta review`

### Adding an Erlang Runtime Test

1. Add function to appropriate `*_tests.erl` file
2. Name it `descriptive_name_test()` (EUnit convention)
3. Run `cd runtime && rebar3 eunit`
4. If the module tests path confinement, git operations or anything else whose
   behaviour differs per OS (canonical paths, case folding, symlinks, line
   endings), put `-beamtalk_path_sensitive(true).` under its `-module(...)`. `just
   test-runtime-paths` (run on macOS by `ci-platforms.yml`) selects
   modules by that attribute, so there is no list to edit. `just
   lint-path-test-modules` (part of `lint-repo`) fails on a module whose name
   contains `path`/`paths`, `git`, `staging` or `workspace_file` and has no
   attribute; `-beamtalk_path_sensitive(false).` with a comment opts a module out.

### Adding a Codegen Simulation Test

1. Add to `runtime/apps/beamtalk_runtime/test/beamtalk_codegen_simulation_tests.erl`
2. Manually construct state as compiler would generate
3. Run `cd runtime && rebar3 eunit --module=beamtalk_codegen_simulation_tests`

### Adding a Stdlib Test (Bootstrap Primitives)

1. Create `stdlib/bootstrap-test/my_feature.btscript`
2. Add expressions with `// => expected_result` annotations
3. Optionally use `// @load path/to/fixture.bt` for fixtures
4. Run `just test-stdlib`

Example test file:
```beamtalk
// Test my new feature
myExpression
// => expected_result

// Wildcard (run but don't check value)
sideEffectExpression
// => _
```

**Use this for:** Bootstrap-critical primitives only (arithmetic, booleans, equality, strings, errors, exceptions). Most new tests should use BUnit instead.

### Adding a BUnit Test (TestCase Classes)

1. Create `stdlib/test/my_feature_test.bt` with `TestCase subclass: MyFeatureTest`
2. If you need a helper class, add it to `stdlib/test/fixtures/` — it will be auto-compiled
3. Add test methods prefixed with `test` (auto-discovered)
4. Optionally add `setUp`/`tearDown` for lifecycle
5. Run `just test-bunit`

Example test file:
```beamtalk
// Fixture classes from stdlib/test/fixtures/ are automatically available
TestCase subclass: MyFeatureTest
  setUp =>
    self.thing := MyThing new

  testBasicBehavior =>
    self assert: (self.thing doSomething) equals: 42

  testErrorCase =>
    self should: [self.thing badMethod] raise: #does_not_understand
```

**Use this for:** Stateful tests with setup/teardown, complex scenarios with multiple assertions, actor interaction tests.

### Adding a REPL Protocol Test (REPL/Workspace Integration)

1. Create or edit a `.btscript` file in `tests/repl-protocol/cases/`
2. Add expressions with `// => expected_result` annotations
3. Run `just test-repl-protocol`

**Use this for:** Workspace bindings, REPL commands, variable persistence, `ERROR:` patterns.

Example test file:
```smalltalk
// Test workspace feature
Transcript show: "hello"
// => nil
```

### Cross-Platform Temp Paths

**Never hardcode `/tmp/` in tests.** This breaks on Windows where `/tmp` does not exist.

Use `File tempDirectory` to get the OS temp directory, then build paths from it:

```erlang
// In .btscript (e2e) or .bt (BUnit) tests:
tmp := File tempDirectory       // OS temp dir (e.g. /tmp or $TMPDIR on Unix, %TEMP% on Windows)
path := tmp ++ "/bt_my_test_file.txt"

// In Erlang tests:
TmpDir = beamtalk_file:'tempDirectory'(),
Path = <<TmpDir/binary, "/my_test_file.txt">>,
```

For BUnit tests (`stdlib/test/*.bt`), prefer relative paths under `target/bt-test-tmp/` when possible — these don't need cross-platform handling. Use `File tempDirectory` only when an absolute path is required.

---

## Debugging Test Failures

### Rust tests
```bash
cargo test -- --nocapture              # Show println! output
cargo test test_name -- --nocapture    # Run specific test
RUST_BACKTRACE=1 cargo test            # Show backtraces
```

### Snapshot differences
```bash
cargo insta review                     # Interactive diff viewer
```

### Erlang tests
```bash
cd runtime
rebar3 eunit --module=module_name      # Run single module
rebar3 shell                           # Interactive debugging
```

### Integration test failures
```bash
# Check a workspace node is running
ps aux | grep beamtalk
./target/debug/beamtalk workspace list

# Run a node in the foreground to see output (needs epmd)
./target/debug/beamtalk repl --foreground
```

---

## Metamorphic Testing (Semantics-Preserving Transforms)

Hand-written `// =>` assertions can only catch bugs someone thought to write
a literal for. The bug classes that escape them are the *silently wrong*
ones: the ADR 0110 NLR-relay bug returned the correct value while losing a
class-var mutation; state-threading bugs produce wrong values only under
specific mutation-in-control-flow shapes (BT-1226). Metamorphic testing
catches these without a reference implementation: apply a transformation
that must not change semantics, then assert the transformed program
evaluates to the same result as the original (BT-3117).

**Location:** `crates/beamtalk-cli/src/commands/test_metamorphic.rs`
(hidden dev command `beamtalk test-metamorphic`)

**Corpus:** every `// =>` expression in `stdlib/bootstrap-test/*.btscript` —
reuses `test_stdlib`'s exact parse → compile-to-Core-Erlang → `EUnit`
execution pipeline for both the original and the transformed variant, so
both run through the real compiler rather than a second hand-rolled
evaluator.

**Transforms** (each a probe into closure conversion, variable scoping, and
state threading):

| Transform | `expr` becomes |
|---|---|
| Block-wrap | `[expr] value` |
| Rename-locals | consistent alpha-rename of every name *bound* inside `expr` (block params, `:=` targets, match-pattern bindings) — free variables are left alone |
| Redundant-temp | `[tmp := expr. tmp] value` |

Each transform's output is unparsed and re-parsed before use (mirroring
`unparse`'s own `unparse_roundtrip_preserves_structure` property test) — a
transform that doesn't round-trip cleanly is skipped for that unit rather
than fed into the compiler. A unit shaped exactly `name := value` (a
`.btscript`-format cross-unit REPL-turn binding, detected by
`test_stdlib::extract_assignment_var`) is carried through unchanged instead
of transformed, so later units in the same file that reference `name` keep
seeing it — transforming that unit's outer shape would defeat the text-match
`extract_assignment_var` uses, which is a corpus-format artifact, not a real
semantics change.

### Running locally

```bash
just test-metamorphic                                  # full bootstrap-test corpus, ~5s
just test-metamorphic bootstrap-test/blocks.btscript    # single file
```

Runs in CI in the `test-beam` job (`.github/actions/beam-suite-beam`: `just
run-test-bunit` → `just run-test-metamorphic` → `just run-test-examples`) —
cheap enough (~5s over the full corpus) to run on every PR rather than
nightly-only.

### Interpreting a failure

A failure means a semantics-preserving transform changed a unit's result —
report includes the transformed source, the transform name (in the file
label, e.g. `blocks [rename_locals]`), and both the expected and actual
values (`beamtalk_stdlib_test`'s usual `FAIL <location>` / `expected: ...` /
`got: ...` block). Treat it exactly like a `core_lint`/fuzz finding: it means
codegen or analysis is doing something shape-dependent that it shouldn't.

---

## Random programs (`scripts/dev/random-programs`, BT-7135)

Generated programs that end and touch nothing outside themselves run as methods of a value, a class and an actor, in a default and an `--optimize` build, and at the prompt. The results are compared with each other and with a small reference interpreter. No CI job runs it. It is a step by hand: **5,000 new programs before each release, and for each larger change** to codegen, state threading, the optimizer or the prompt.

1. Run them, on the commit to be released or merged. The seed is the date and four zeros, so each day has new programs and anyone can repeat a run; for a second run on the same day write `5000` instead of `0000`. This takes about eleven minutes on 4 cores.

   ```bash
   CARGO_PROFILE_DEV_DEBUG_ASSERTIONS=false just build
   python3 scripts/dev/random-programs/run.py --bt "$PWD"/target/debug/beamtalk --count 5000 --seed $(date +%Y%m%d)0000
   ```

2. Pass: the last lines say `0 programs differ, 0 results are missing`. Rejections that [`known.txt`](../../scripts/dev/random-programs/known.txt) lists are counted under `known` with their issue. The file never excuses a wrong result.
3. For each `DIFF`, reduce the program (`reduce.py SEED`, or by hand) and run the few lines on this build and on the last release.
   - **A wrong result** (a different value, or a value where an error is due) blocks the release or the merge. File an issue with the lines, how likely ordinary code is to hit them, a workaround, and whether the last release has it. The owner decides about a release that would ship with it.
   - **A rejection with an internal text** that the last release has too: file an issue and add its text to `known.txt`. A new one is a regression and blocks like a wrong result.
   - **A mistake in the reference** (`lang.py`): correct it there.
4. The fix gets a test of its own (a corpus or BUnit test), not only a clean run, and deletes its line in `known.txt`. Then run the numbers that differed again (`--ids FILE`), and 5,000 new ones: a fix often uncovers a neighbour.
5. Write down, in the release's issue or in the PR: the seed, the commit and the summary line.

The [README](../../scripts/dev/random-programs/README.md) says how to read the output.

---

## Random class sessions (`scripts/dev/random-class-sessions`, BT-7156)

Generated sessions at the prompt change classes at random: methods and classes are saved, renamed, removed, loaded, flushed and undone. A third kind of session changes constructors and sends `new` and `new:` in every way (ADR 0170). What the classes answer and what the files say is compared with a small model. No CI job runs it: use it for a change to loading, flushing, undo, renames or constructors, and before a release.

```bash
just build
python3 scripts/dev/random-class-sessions/run.py --bt target/debug/beamtalk
```

The [README](../../scripts/dev/random-class-sessions/README.md) says what is compared and how to read a difference.

---

## Fuzzing (Parser & Compile Pipeline Crash Safety)

Fuzzing tests the compiler's robustness by feeding it random or mutated input to detect crashes, infinite loops, and excessive memory use. Two targets, at different pipeline depths (BT-3124):

| Target | Pipeline depth | Corpus |
|---|---|---|
| `parse_arbitrary` | lex → parse | `fuzz/corpus/parse_arbitrary/` (seed files copied from `examples/` and `tests/repl-protocol/cases/` — `find fuzz/corpus/parse_arbitrary -maxdepth 1 -type f \| wc -l` for the current count) |
| `compile_pipeline` | lex → parse → analyse → codegen | `stdlib/test/*.bt` + `tests/repl-protocol/cases/*.btscript`, referenced live as extra `cargo fuzz run` corpus dirs, plus `fuzz/corpus/compile_pipeline/` for fuzzer-discovered growth |

`compile_pipeline`'s seeds are *not* copied into the repo: `cargo fuzz run <target> [corpus_dir]...` accepts any number of corpus directories, so it points straight at `stdlib/test` and `tests/repl-protocol/cases` (see `Justfile`'s `fuzz`/`fuzz-corpus-lint` recipes and `.github/workflows/fuzz.yml`). Seeds this way always match the current test suite — no separate copy step to remember, no snapshot to go stale. `fuzz/corpus/compile_pipeline/` is fully gitignored and holds only what the fuzzer itself discovers (it's the first/writable dir in the list). `parse_arbitrary` predates this convention and still uses a committed snapshot; `compile_pipeline` (BT-3124) is the newer pattern and is the one to follow for any future fuzz target.

**Technology:** cargo-fuzz (libFuzzer)

`compile_pipeline` additionally asserts, whenever `generate_module` returns `Ok`, that the output is structurally valid Core Erlang — the same checks `core_erlang_validity_tests.rs`'s proptest suite runs, shared via `beamtalk_core::test_helpers::test_support::core_erlang_structural_issues` so the two never drift.

### Running Locally

```bash
# Fuzz both targets for 60 seconds each (default)
just fuzz

# Fuzz both targets for a specific duration each
just fuzz 300  # 5 minutes per target

# Or use cargo directly, one target at a time
cargo +nightly fuzz run parse_arbitrary -- -max_total_time=60
cargo +nightly fuzz run compile_pipeline fuzz/corpus/compile_pipeline stdlib/test tests/repl-protocol/cases -- -max_total_time=60
```

**Requirements:**
- Rust nightly toolchain
- cargo-fuzz: `cargo install cargo-fuzz`

### What Fuzzing Tests

| Test Type | What It Catches |
|-----------|-----------------|
| **Crash safety** | Panics on unexpected token sequences |
| **Infinite loops** | Hangs during error recovery |
| **Stack overflow** | Deeply nested expressions causing stack exhaustion |
| **Out-of-memory** | Excessive memory allocation on malformed input |
| **Index bounds** | Array/buffer out-of-bounds access |

### CI Integration

Fuzzing runs nightly (not per-PR) via `.github/workflows/fuzz.yml`, one job per target:
- Duration: 5 minutes per target per run (split from a single 10-minute `parse_arbitrary`-only run when `compile_pipeline` was added, BT-3124)
- Memory limit: 4GB RSS
- Artifacts uploaded on failure
- A failed run is triaged by `fuzz-triage.yml`, which files or updates an issue (it replaced the GitHub-issue steps in `fuzz.yml`)

**Why nightly?** Fuzzing is too slow for per-PR CI (minutes to hours). Nightly runs catch regressions without blocking development.

### Corpus-Through-BEAM Lint (`compile_pipeline` only)

`compile_pipeline`'s structural-validity check catches Core Erlang that's broken in ways beamtalk's own codegen can detect (unbalanced delimiters, missing `module`/`end`, Rust format-artifact leaks) — but not "codegen thinks this is fine, and it parses, but `erlc`/`core_lint` still rejects it" (e.g. an unbound variable — the BT-3115 bug class). Putting a real `erlc` compile in the libFuzzer hot loop would be far too slow, so this check runs as a separate nightly job instead:

1. `cargo run --release --example compile_pipeline_corpus -p beamtalk-core -- <out_dir> <corpus_dir>...` — runs every corpus file through the same lex/parse/analyse/codegen pipeline and writes each successful `Ok` output as a `.core` file.
2. `escript scripts/compile-pipeline-corpus-lint.escript <out_dir>` — batch-compiles every `.core` file with `compile:file/2` (`from_core`, `return_errors`, `return_warnings`, `clint`), the same options `beamtalk_build_worker.erl`/`beamtalk_compiler_server.erl` use in production. Prints an actionable per-file report (generated `.core` path, `erlc`/`core_lint` message) and exits non-zero on any failure.

Run both locally in one step:

```bash
just fuzz-corpus-lint
# Or against additional corpus dirs (e.g. fuzzer-grown corpus from a CI artifact):
just fuzz-corpus-lint "stdlib/test tests/repl-protocol/cases fuzz/corpus/compile_pipeline fuzz/artifacts/compile_pipeline"
```

### Interpreting Results

**Success:** No artifacts produced, fuzzer completes normally
```
Done 17654 runs in 60 second(s)
```

**Crash (CRITICAL):** `crash-*` artifacts indicate parser panic
```
artifact_prefix='fuzz/artifacts/parse_arbitrary/'; Test unit written to crash-abc123
```
Action: Fix immediately, parser must never panic on user input.

**Timeout (WARNING):** `timeout-*` artifacts indicate infinite loop (the nightly stops at an input that takes over 60 s and keeps it)
```
SUMMARY: libFuzzer: timeout
```
Action: Investigate error recovery logic, add timeout limits.

**OOM (INFO):** `oom-*` artifacts indicate excessive memory use
```
SUMMARY: libFuzzer: out-of-memory
```
Action: Expected for extremely malformed input. Consider resource limits if frequent.

### Reproducing Failures

```bash
# Reproduce exact crash
cargo +nightly fuzz run parse_arbitrary fuzz/artifacts/parse_arbitrary/crash-abc123

# Minimize test case to smallest reproducer
cargo +nightly fuzz tmin parse_arbitrary fuzz/artifacts/parse_arbitrary/crash-abc123

# Reproduce a hang (also for tmin): without the limit it is reported only after 1200 s
cargo +nightly fuzz run parse_arbitrary fuzz/artifacts/parse_arbitrary/timeout-abc123 -- -timeout=60
```

### Adding Corpus Files

The corpus seeds fuzzing with realistic starting points. To add new files:

```bash
# Copy new .bt file to corpus
cp my_new_test.bt fuzz/corpus/parse_arbitrary/033_my_new_test.bt

# Fuzzer will use it as seed for mutation
just fuzz
```

**Keep corpus in sync:** When adding new `.bt` files to `examples/` or `tests/repl-protocol/cases/`, also copy them to `fuzz/corpus/parse_arbitrary/` so the fuzzer can use them as mutation seeds.

**Corpus minimization:** `cargo +nightly fuzz cmin` rewrites the corpus directory in-place. Run it on a **temporary copy** to avoid deleting tracked seed files:
```bash
# Safe minimization (don't run cmin directly on tracked corpus)
cp -r fuzz/corpus/parse_arbitrary /tmp/corpus-backup
cargo +nightly fuzz cmin parse_arbitrary
# Review changes, restore any deleted seeds if needed
```

### Troubleshooting

**"cargo-fuzz not found":**
```bash
cargo install cargo-fuzz
```

**"nightly toolchain required":**
```bash
rustup toolchain install nightly
```

**"workspace errors":**
Ensure `fuzz` is in `workspace.exclude` in root `Cargo.toml`.

**Fuzzer runs too long:**
Use shorter duration for quick checks:
```bash
just fuzz 5  # 5 seconds
```

**"sanitizer is incompatible with statically linked libc":**
`cargo fuzz` defaults to `--target x86_64-unknown-linux-musl` (a fully static
binary) with AddressSanitizer enabled, and ASan can't instrument a
statically-linked libc. This has been confirmed to build and run fine on the
nightly CI runners (`.github/workflows/fuzz.yml`), so it's environment-specific
-- some sandboxed/restricted dev containers hit it locally. Work around it by
building against the dynamically-linked glibc target instead:
```bash
cargo +nightly fuzz run compile_pipeline --target x86_64-unknown-linux-gnu \
  fuzz/corpus/compile_pipeline stdlib/test tests/repl-protocol/cases -- -max_total_time=60
```
Or use `--sanitizer none` to keep the default musl target without ASan
instrumentation (still real coverage-guided libFuzzer mutation, just without
memory-sanitizer checks -- less relevant here since these targets are pure
safe Rust).

### References

- [Rust Fuzz Book](https://rust-fuzz.github.io/book/) - cargo-fuzz guide
- [ADR 0011](../ADR/0011-robustness-testing-layered-fuzzing.md) - Robustness testing strategy
- Epic: BT-362

---

## Property Testing (Nightly Extended)

Property tests use [proptest](https://proptest-rs.github.io/proptest/) to verify parser invariants over thousands of randomly generated inputs. Standard CI runs 512 cases per property (~0.4s). The nightly run extends this to 10,000 cases to catch rare edge cases.

**Location:** `crates/beamtalk-core/src/source_analysis/parser/property_tests.rs`

**Properties tested:**

| Property | What It Verifies |
|----------|-----------------|
| `parser_never_panics` | Arbitrary UTF-8 input never causes a panic |
| `parser_never_panics_near_valid` | Near-valid Beamtalk fragments don't panic |
| `diagnostic_spans_within_input` | All diagnostic spans have `end <= input.len()` |
| `error_nodes_produce_diagnostics` | Every `Expression::Error` node has diagnostics |
| `error_messages_are_user_facing` | No internal type names leak into error messages |
| `mixed_expression_nesting_is_bounded`, `mixed_type_nesting_is_bounded`, `mixed_pattern_nesting_is_bounded`, `mixed_long_chains_are_bounded` | Nesting past the limit reports the nesting diagnostic, and long chains parse, on a small stack (no stack overflow) |

The cases per property come from `test_support::proptest_config_default()` (at least 512, or
`PROPTEST_CASES` when it is higher).

**Fixed seed (BT-6464).** `proptest_config_default()` also pins `rng_seed` to
`PROPTEST_FIXED_SEED`, so a given commit generates the same cases on every run. A pull request
therefore cannot go red from a rare case that the last run on the same code never drew;
a red proptest on a PR reproduces locally with no seed to copy. Exploration is the nightly run's
job: `fuzz.yml` sets `BEAMTALK_PROPTEST_RANDOM=1`, which gives each run a fresh random seed.
`PROPTEST_RNG_SEED=<u64>` picks a seed explicitly and wins over the fixed one. A new generator or
property changes what the fixed seed draws, so a PR that adds one can still find a case once;
that failure is then stable, and it is a real bug.

### Running Locally

```bash
# Run with default 512 cases (fast, ~0.4s)
cargo test -p beamtalk-core property_tests

# Run with extended cases (matches nightly)
BEAMTALK_PROPTEST_RANDOM=1 PROPTEST_CASES=10000 cargo test -p beamtalk-core property_tests
```

Without `BEAMTALK_PROPTEST_RANDOM=1` the extended run draws 10,000 cases from the fixed seed,
which is deterministic but does not explore new inputs.

### CI Integration

The extended proptest runs nightly alongside cargo-fuzz in the GitHub Actions workflow `.github/workflows/fuzz.yml`:
- Cases per property: 10,000 (vs 512 in standard CI)
- Random seed each run (`BEAMTALK_PROPTEST_RANDOM=1`); standard CI uses the fixed seed
- Schedule: 2 AM UTC daily (same as fuzzing)
- Can be triggered manually via `workflow_dispatch`
- Proptest automatically shrinks failures to minimal reproducing cases

**Why nightly?** 10,000 cases × 9 properties takes longer than is appropriate for per-PR CI. Nightly runs provide deeper exploration without slowing development.

### Interpreting Results

**Success:** All 9 properties pass with 10,000 cases each.

**Failure:** Proptest finds a failing input and shrinks it to the smallest reproducer. The shrunk case and a seed are printed in the test output. Example:
```text
proptest: Seed for failing test: 0x1234abcd...
proptest: Shrink failed: parser panicked on input "\x00\xff"
```

To reproduce a specific failure, use the seed from the output with `PROPTEST_REPLAY`:
```bash
PROPTEST_REPLAY="0x1234abcd..." cargo test -p beamtalk-core property_tests -- parser_never_panics
```

Proptest also persists failures in `proptest-regressions/` files, so they are automatically replayed on subsequent test runs.

### Standard CI vs Nightly

| | Standard CI | Nightly |
|---|---|---|
| Cases per property | 512 | 10,000 |
| RNG seed | Fixed (`PROPTEST_FIXED_SEED`) | Random |
| Duration | ~0.4s | ~10s |
| Runs on | Every PR | Daily at 2 AM UTC |
| Trigger | Automatic | Schedule + manual |
| Configured via | `ProptestConfig` in source | `PROPTEST_CASES`, `BEAMTALK_PROPTEST_RANDOM` env vars |

### References

- [proptest documentation](https://proptest-rs.github.io/proptest/) - Property testing framework
- [ADR 0011](../ADR/0011-robustness-testing-layered-fuzzing.md) - Robustness testing strategy
- Epic: BT-362

---

## Grammar-Driven Program Generator (BT-3116)

`near_valid_from(FRAGMENTS)` (`test_support`) in `core_erlang_validity_tests.rs` builds inputs from
a small hand-curated `FRAGMENTS` array plus truncation/concatenation —
useful for "never panics" robustness, but shallow: it can't reach nested
blocks with captures, `^` inside nested closures, or multi-statement bodies
threading local state, and shrinking only ever truncates a string rather
than simplifying a tree. `arb_program` generates *well-formed* programs as
typed AST values instead — `Object subclass:` with a single `run` method
whose body is built from a small grammar (literals, `true`/`false`/`nil`,
local/parameter references, unary/binary/keyword sends, `ifTrue:ifFalse:`,
self-invoking blocks, and a staged prelude-then-tail body that threads
freshly bound locals into later statements and occasionally returns early
via `^`). Because the values are real `ast::Module` trees, proptest's
built-in shrinking simplifies the tree structurally (fewer statements,
smaller sub-expressions) instead of chopping the string arbitrarily.

**Location:** `crate::test_helpers::test_support::arb_program` (`crates/beamtalk-core/src/test_helpers.rs`)

**Properties:** `crates/beamtalk-codegen/src/core_erlang_validity_tests.rs`, in a second `proptest!` block below the `FRAGMENTS`-based one (that block is kept as-is — it intentionally also covers ill-formed/truncated input this generator never produces):

| Property | What it verifies |
|---|---|
| `program_gen_round_trip` | A generated program's `unparse_module` output re-parses with zero error diagnostics |
| `program_gen_codegen_validity` | Whenever `generate_module` accepts a generated program, its output passes the same structural-validity checks (`core_erlang_structural_issues`) as the `FRAGMENTS`-based properties |

### Running Locally

```bash
cargo test -p beamtalk-codegen --lib core_erlang_validity_tests
# Extended run, matches nightly-style depth:
PROPTEST_CASES=3000 cargo test -p beamtalk-codegen --lib core_erlang_validity_tests --release -- --nocapture
```

### Scope (Tier 1 only)

The grammar currently covers expression-level shapes reachable from a single
method body: literals, sends, conditionals, blocks, and local-variable
threading. It does **not** generate class definitions with multiple methods,
actor state (`state:` declarations), field mutation, `whileTrue:`, or
collection literals — a second, feature-flagged tier covering those shapes
was considered but deliberately deferred (per the originating issue: "don't
gate on the generator issue; the bootstrap corpus is enough to start").
Extend `arb_expr`/`arb_body` in `test_support` when a new shape needs
generator coverage rather than adding a second generator elsewhere.

## Concuerror (Exhaustive Schedules of Small Protocols)

[Concuerror](https://github.com/parapluu/Concuerror) runs a short test under every interleaving of its processes and reports the ones that fail. `just concuerror` runs the tests in `runtime/concuerror/`. It is a **local tool, not a CI job**: nothing in PR CI, nightly or `just ci` runs it (BT-6412).

**When to use it:** a protocol between two to four processes, where the bug is an ordering (a reply racing a `'DOWN'`, a verdict racing a kill, a timeout racing a reply) that a normal test passes by luck. The first use found BT-6414: `beamtalk_repl_jobs:interrupt/2` against a job finishing by itself. `beamtalk_stop:stop/3` (BT-6415) holds on every schedule of its three cases (in time, past the deadline, target dies by itself). `beamtalk_ets_heir:ensure_table/2` (BT-6417) crashed a claimant that lost the creation race for a table name; fixed. A module whose only ETS use is `new`, `info`, `whereis`, `insert`, `lookup`, `give_away` and the heir transfer fits; `ets:setopts` is not supported.

**When not to:** anything that reaches ETS-heavy state, ports, the code server, telemetry or the process dictionary of more than a few modules. The test needs those modules replaced by stubs, and past about 100 lines of stubs the test checks the stubs, not the code. The spike (BT-6412) gated out the actor synchronous call with a timeout (`beamtalk_actor_send:sync_call` pulls in telemetry, class resolution, the call-stack context and the error modules) and the install journal's recovery rule (about eight loader and changelog modules and the code server). Do not restructure a module to fit Concuerror.

**How a test is written:** compile the real module, stub only what it calls (`stubs/`), and assert the contract on the messages the owner sees, in arrival order. Concuerror does not support `process_info(Pid, parent)`; `build_jobs.sh` routes that one call through a shim in a *copy* of the module. `erlang:monitor/3` is unsupported too: `build_heir.sh` routes the heir's `gen_server:call` (BT-6417; OTP 28's `gen:call` uses `erlang:monitor/3`) through `cc_shim:call/2`. `build_stop.sh` routes the `sys:terminate/3` call of `beamtalk_stop` (BT-6415, `cc_stop_tests`) through `stubs/cc_sys.erl`. Concuerror also models `demonitor(Ref, [flush])` of a monitor on an already-dead pid as leaving the `noproc` `'DOWN'` behind, which the VM never does; `cc_stop_tests` lets exactly that one message through. The test-run stops test (BT-6416, `cc_stops_tests`: `cancel-tests` racing a run that registers late or finishes, 52 and 64 schedules) uses the real `beamtalk_repl_test_runs` and a *copy* of `beamtalk_repl_test_stops` with two edits: `gen_server:call/3` (it uses `monitor/3`) goes to `cc_shim:call/2`, and the self-re-arming sweep timer (an infinite schedule) is dropped. A test must fail when the contract is broken: before relying on one, break the code (swap two lines) and watch it fail.

**What runs:** `interrupt_vs_finish` (the job interrupt, BT-6414) and four `beamtalk_local_pg` tests (BT-6418): a member joining twice while it is left, joining once while it is left, dying while a join and a leave for it are in flight, and a reader listing while it joins and dies. The `local_pg` tests run the real module over a real `pg` scope, on renamed copies of `gen_server`/`gen`/`pg` that `build_pg.sh` patches (Concuerror lacks `erlang:monitor/3`, `net_kernel:monitor_nodes` and `nodes()`). At every snapshot of the scope they check the join count, that the scope's monitors and its table agree (a member is listed exactly when it is monitored, so a handled `'DOWN'` leaves nothing listed and no monitor outlives the last group). They cannot wait for a dying member's `'DOWN'` to arrive: Concuerror starves a retry loop, so "the dead member is gone in the end" is not checked.

**Install:** `run.sh` clones Concuerror at a pinned commit into `runtime/_build/concuerror` (git-ignored) and builds it with the `erl` on `PATH` (the `.tool-versions` OTP). It is not in `rebar.config` or `rebar.lock`, so it is not a dependency of anything we build or ship. It was run on OTP 28, the lower bound of the supported window; it was not run on OTP 29.

## Performance Testing

Targets for tooling responsiveness, from the Performance Targets in
[rust-guidelines.md](rust-guidelines.md):

| Operation | Target |
|-----------|--------|
| Keystroke response | <50ms |
| File save diagnostics | <100ms |
| Project-wide find references | <500ms |

No test enforces these targets. What runs today: `just test-benches-smoke` (the criterion
benches, one pass each) and `just test-perf-smoke` (the `runtime/perf` escripts with tiny counts),
both nightly so they cannot rot; the measurements and harnesses are in
[benchmarks.md](benchmarks.md).

---

## Post-Merge CI Triage (BT-4211)

Some checks (macOS, desktop, the corpus tier, the full-environment tier, coverage) are not gating on PRs, so a red `main` can go unnoticed. When one of the workflows in `ci-triage.yml`'s `workflows:` list (`CI`, `Nightly`, `CI (all platforms)`, `Nightly Coverage`, `Corpus Tier`, `Full-environment tier`, `CI Budget`, `Lint on macOS`) fails on `main`, or is dispatched and fails, `.github/workflows/ci-triage.yml` runs Claude over the failed jobs' logs. It finds the culprit commit range (last tested green commit to the red one; `cancelled` runs, whose commit was never tested, are skipped), names the likely PR, and files or updates an issue, in Linear or on GitHub as `.github/issue-tracker.json` says ([issues.md](issues.md)):

- an existing open issue (or one closed or cancelled in the last 7 days) for the same failure gets a comment, and is reopened if the failure is back;
- known-flaky failures (`Flaky:` issues) get a comment instead of a new regression issue;
- otherwise one `main red: <job> — <cause> (since #PR)` Bug is filed (Urgent if `lint`, `test-rust`, `test-corpus` or the build is red, because that blocks merges; High otherwise, including a red `platform-check` or `platform-desktop`, which is opt-in and not a required check).

It triages only: it never pushes, opens PRs, re-runs workflows or runs tests. It never runs for PR or fork runs, so the Claude and Linear secrets are not exposed to them.

With the tracker `github` the agent can write nothing. A step gives it the known issues (`bt-ci triage known`: only texts by people with write access and by our own workflows), it answers with findings, and `triage-file.yml`, a job without an agent, checks and files them. A finding about security is held back: it isn't filed and the run turns red. The agent's transcript is never uploaded, as artifacts are public. The fuzzing agent reproduces a failure with `bt-ci triage reproduce` only, which takes no free arguments of `cargo` and hands on no key. Neither agent has `git` or `gh`, whose options can print keys, send them away or write files: `bt-ci triage read` stands in. The new issues have `needs-spec`, since only a person sets `agent-ready`.

The prompt is `.github/claude-ci-triage-prompt.md`; the setup shared with `fuzz-triage.yml` is the composite action `.github/actions/claude-triage`. `workflow_run` workflows run from the default branch, so to test a change, dispatch it against a past failed main run (`gh workflow run ci-triage.yml -f run_id=<id>`), keeping in mind that it writes to the issue tracker. If any workflow on that list is renamed, update the `workflows:` list in `ci-triage.yml`.

`Lint on macOS` (`lint-macos.yml`, BT-7256) runs `just lint` on a Mac on Mondays and by hand
(`gh workflow run lint-macos.yml`), with macOS's own `sed`, `grep`, `tar`, `awk` and bash 3.2: the job removes
the GNU ones that the runner image has from Homebrew. Every other lint job runs on Linux, so before this a
check that can't pass on a Mac was seen on a developer's machine first (BT-7246). It doesn't run on pull
requests or in the nightly.

---

## Surface Parity

When adding or modifying operations across surfaces (CLI, REPL, MCP, LSP), consult the [Surface Parity Map](surface-parity.md) to ensure consistent coverage. Any operation not labelled `surface-specific` must produce equivalent output across all surfaces where it appears.

---

## References

- [Surface Parity Map](surface-parity.md) - Cross-surface operation coverage matrix
- [ADR 0014: Beamtalk Test Framework](../ADR/0014-beamtalk-test-framework.md) - Architecture decision for the three-layer test strategy
- [test-package-compiler/README.md](../../test-package-compiler/README.md) - Snapshot test details
- [tests/repl-protocol/README.md](../../tests/repl-protocol/README.md) - REPL protocol test framework details
- [runtime/README.md](../../runtime/README.md) - Erlang runtime test details
- [AGENTS.md](../../AGENTS.md) - Development guidelines
- [insta documentation](https://insta.rs/) - Snapshot testing framework
