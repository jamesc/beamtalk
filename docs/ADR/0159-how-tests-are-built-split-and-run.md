# ADR 0159: How Tests Are Built, Split and Run in CI and Locally

## Status
Proposed (2026-12-12)

This is a draft for the owner to review. Six of its decisions change required checks, or what a green pull request or a green `main` means. Those are the owner's to make. They are marked **Owner's call** where they appear and are collected in [Decisions reserved to the owner](#decisions-reserved-to-the-owner). The ADR gives a recommendation and the trade-off for each. Nothing here is settled until the owner says so.

The measurements are in the companion file, [ADR 0159 Evidence](0159-test-build-split-run-evidence.md). Section numbers below such as "Evidence 1.3" point into it.

## Context

### The problem

The test suites are slow. BT-6067 asked why, and asked for a design before more piecemeal fixes land.

A pull request that touches code takes a median of **23.1 minutes** of wall-clock and **86.9 runner-minutes** (20 recent runs). A push to `main` takes 26.1 minutes and 130 runner-minutes, plus 36 more for the corpus tier, about **166 runner-minutes per merge** (Evidence 1.1). `main` took about 20 merges a day over the last three months.

The cause is how the tests are run, not how many there are. Exact duplicate tests are about 126 of 33,000.

### What the measurements show

**1. The same build runs in every job.** Each job that needs the compiler, the runtime and the stdlib runs `just build` itself: 4.2 to 4.5 minutes with a warm cache. A pull request does this in four jobs every time and in up to six. That is 17 to 26 runner-minutes of identical work. A push to `main` does it in nine jobs, about 40 of its 130 runner-minutes (Evidence 1.3).

**2. The longest job is one unsplit Rust run.** `test-rust` takes 22.4 minutes. Inside it, the build is 4.8 minutes and the nextest run is 14.3 minutes. A further 1.7 minutes recompiles one crate for the hermetic-home check (Evidence 1.3).

**3. A few Rust tests hold most of the time.** 200 of the 14,092 tests take 67% of the test time. 250 tests that drive the `beamtalk` binary as a subprocess take 40%. The 28 `cli_release` tests alone take 15%. One test takes 182 seconds. The 6,086 unit tests of `beamtalk-core` take 3% (Evidence 2.1).

**4. EUnit runs in one node, in one fixed order.** It takes 11.2 minutes. Only 52% of that is test bodies. 31% is fixture setup and teardown, and 17% is starting `rebar3` twice. Eighteen tests wait for a real 5 to 10 second timeout to expire; together they take two minutes (Evidence 2.2).

**5. BUnit is slow to compile and fast to run.** The 10,896 tests run in 21 seconds, because test classes already run concurrently. The other 224 of its 245 seconds compile the 551 test files (Evidence 2.3).

**6. The second OTP version has caught no version-specific bug in three months.** `main` runs `test-beam`, `test-runtime` and `test-dialyzer` on OTP 28 and OTP 29. In 182 failed `main` runs, a test step failed on one leg and passed on the other 23 times. None of the 23 was a defect of one OTP version. Twenty-one were races or timing assumptions, one was a starved runner and one is unknown (Evidence 3).

### Three things the issue assumed that the measurements correct

- **A pull request already runs one OTP version.** `test-beam`, `test-runtime` and `test-dialyzer` run only the newest OTP in the window on a pull request (BT-4209). The "126 runner-minutes" in BT-6067 is a push to `main`, not a pull request. The full window runs after merge.
- **A wait helper already exists.** `beamtalk_test_wait` (BT-4677) polls every 5 ms with a budget in milliseconds, and is called 489 times. 71 `timer:sleep` calls remain, each with the `%% sleep: <why>` note the banned-pattern lint requires. So question 4 is about the remaining waits and a time limit, not a new helper.
- **No merge-queue run exists.** `docs/development/testing-strategy.md` § Merge queue says `main` is merged through a queue that runs the full OTP window and, when the path gate matches, the corpus tier. The GitHub API lists no `merge_group` run of `ci.yml` or of `claude-review-queue.yml`, at any date. Branch protection requires `ci-ok` and `Claude BeamTalk Review`. If the queue is off, a pull request merges on one OTP version and without the corpus tier, and both are first checked on `main`. This ADR does not decide whether the queue should be on. It records the gap, because it changes what "green" means today (see [Decisions reserved to the owner](#decisions-reserved-to-the-owner), item 2).

### What already exists, so this ADR does not duplicate it

| Thing | Where | Used here for |
|---|---|---|
| One required check that every job feeds | `ci-ok`, `scripts/ci/ci_ok.py` | Stays the only CI check branch protection requires |
| Path gates, computed once | the `changes` job in `ci.yml` | Question 7 |
| Shared Rust cache, saved from `main` only | `setup-beamtalk`, `shared-key: linux-test` (BT-4609) | Input to the one build job |
| nextest partitions and a proof that shards cover every test once | `test-rust-platform-shard`, `check-rust-platform-partition` (BT-5771) | Question 5 |
| A runner that starts EUnit modules in fresh nodes, several at a time | `scripts/ci/eunit-isolation.escript` (BT-4934) | Question 3 |
| The shared waiter | `beamtalk_test_wait` (BT-4677) | Question 4 |
| A report of the slowest nextest binaries and tests | `scripts/ci/nextest_slowest.py` (BT-5771) | Question 9 |
| Allowlists that may only shrink | `scripts/ci/banned-patterns-allowlist.txt` | Question 4 |
| Concurrent test classes | `beamtalk test --jobs` | The model for EUnit |
| The external acceptance gate | ADR 0154, beamtalk-uat | The top layer in question 6 |

### Related work this ADR builds on and does not repeat

All are under epic BT-6046 unless noted.

| Issue | What it does | How this ADR relates |
|---|---|---|
| BT-6047 | `just ci` runs what CI runs, with independent groups in parallel | Does the mechanics of question 8. This ADR sets its target and the one table it reads |
| BT-6049 | Retire in-repo suites that UAT covers; move `test-install` and `test-cluster` off the pull request | Owns that change to required checks. This ADR gives its timing: `test-install` is 9.9 runner-minutes per pull request and the `cli_release` tests are 15% of Rust test time |
| BT-6051 | Catch EUnit order dependence before merge | Becomes cheap once EUnit runs in node groups (question 3) |
| BT-6052 | One `ensure_server` helper, symmetric start and stop | A precondition of question 3 |
| BT-6054 | One typed tool for the CI gating scripts | Home for the shard table and the budget check |
| BT-6066 | Classify tests that reach into runtime internals | Not a precondition. It lowers the cost of later runtime changes, not of this design |
| BT-6068 | Research: the same behaviour tested at several layers | Will propose layer-pair rules. Question 6 leaves a slot for them |

### Constraints

- This ADR changes no workflow, recipe or test. It is the design the implementation issues will follow.
- The corpus tier and the opt-in labels (`ci:corpus`, `ci:core-diff`, `ci:uat`, `ci:all-platforms`) keep their meaning.
- `ci-ok` stays the single CI check that branch protection requires.
- A test is never skipped, disabled or quarantined to meet a time target.

## Decision

The short form:

1. One job builds. Test jobs download what it built.
2. A pull request keeps one OTP version. The full window moves from every merge to nightly. **Owner's call.**
3. EUnit runs as several node groups in parallel, on one runner.
4. `beamtalk_test_wait` is the only way to wait. Every layer gets a per-test budget and a hard limit. **Owner's call** on the limit failing pull requests.
5. The Rust fast tier runs as nextest partitions of one archive.
6. Each layer has a stated purpose, a default use and a cost.
7. Selection stays at the job level. No per-test selection.
8. `just ci` reads the same table as CI.
9. A pull request should take 14 minutes and 75 runner-minutes. A scheduled check holds the line. **Owner's call** on whether it blocks.

The sections below give each decision, the alternatives and the reason.

### 1. Build once

**Decision.** One job per operating system builds the Rust binaries, the test binaries, the runtime and the stdlib. Every other job in that workflow run downloads the result and runs tests. It does not build.

The build job publishes two artifacts with `actions/upload-artifact`:

| Artifact | Contents | Size (Evidence 2.4) | Depends on OTP |
|---|---|---|---|
| `rust-tests` | The nextest archive: every test binary, plus the `beamtalk`, `beamtalk-compiler-port`, `beamtalk-exec`, `beamtalk-lsp` and `beamtalk-mcp` binaries the integration tests run | 357 MB | No |
| `beam-otp<N>` | `runtime/_build`, the stdlib `ebin`, the example corpus | 29 MB | Yes |

```yaml
# Sketch only. The implementation issue writes the real workflow.
build:
  steps:
    - uses: ./.github/actions/setup-beamtalk     # restores main's shared Rust cache
    - run: just build
    - run: cargo nextest archive --lib --bins --tests --examples --archive-file rust-tests.tar.zst
    - uses: actions/upload-artifact   # rust-tests, compression-level 0, retention 1 day
    - uses: actions/upload-artifact   # beam-otp28

test-rust:
  needs: build
  strategy: { matrix: { shard: [1, 2, 3] } }
  steps:
    - uses: actions/checkout          # nextest needs the same revision's sources
    - uses: actions/download-artifact # rust-tests, beam-otp28
    - run: just run-test-rust --archive rust-tests.tar.zst --partition slice:${{ matrix.shard }}/3
```

**The key.** There is none. An artifact belongs to its workflow run, and a run is one commit. Nothing can be stale and nothing is shared between pull requests. The shared Rust cache stays as it is, as the build job's input: saved from `main` only, restored by pull requests.

**Recipes split into build and run.** Today a test recipe depends on `build-stdlib` and calls `cargo run`, so it cannot run against a downloaded tree without cargo rebuilding. Each test recipe gets a run-only form that takes the built tree as given. `just test-x` stays as "build, then run" for local use. BT-6047 and BT-6048 own the recipe changes.

**A leg on another OTP version** downloads `rust-tests` and builds only the BEAM part itself with the downloaded `beamtalk` binary. That is the runtime compile and the stdlib build, about 1.5 minutes, not the 4.3 minute full build.

**Windows and macOS.** The same shape, inside `ci-platforms.yml` and `nightly.yml`: where a platform has more than one job, one of them builds and the others download. Artifacts are never shared across operating systems. A platform with one job does not change. Runners of one operating system check out to the same path, so the archive needs no path remapping; `--workspace-remap` is the fallback if that stops being true.

**What keeps its own build, on purpose.**

- `test-install` builds from a clean checkout with no cache. That is its point (BT-4119).
- `lint` compiles for clippy, which is a different cargo invocation.
- `check-release-build` uses the release profile.

**What this buys.** Build-once does not shorten wall-clock by itself: today every job builds in parallel. It removes about 10 to 20 runner-minutes from a pull request (the repeated builds, less the one build job and the downloads), and it makes shards cheap. A shard that downloads costs about a minute of overhead. A shard that builds costs about five. Decisions 3 and 5 depend on that.

**Alternatives.**

- *Keep one build per job, shared cache only (today).* Rejected: it is where 17 to 26 runner-minutes go, and it makes every extra shard cost a build.
- *A compiler cache (sccache) in every job.* Rejected: the shared Rust cache already covers the dependencies. The 3.0 minutes that remain compile the workspace's own crates, which change on every pull request, so a compiler cache would miss them too. It also does nothing for the stdlib build.
- *Publish through `actions/cache` keyed on the commit.* Rejected: a cache saved from a pull request is scoped to that pull request and counts against the repository's 10 GB cap. BT-4609 already had to stop per-PR cache saves for that reason.

### 2. OTP matrix

**Decision, unchanged part.** A pull request runs the BEAM suites (`test-beam`, `test-runtime`, `test-dialyzer`) on the newest OTP in the support window, and every other job on the OTP in `.tool-versions`. This is today's rule (BT-4209). Between them a pull request touches both versions of a two-version window.

**Recommendation. Owner's call.** Move the rest of the window from every push to `main` to once a night, plus any pull request that changes `otp-support.toml`, `.tool-versions` or `runtime/rebar.config*`.

| | Today | Recommended |
|---|---|---|
| Pull request | Newest OTP for the BEAM suites | Same |
| Push to `main` | Every OTP in the window | Same as a pull request, every path gate true |
| Nightly | Does not cover the older OTP on Linux | Every OTP in the window |
| Cost of the extra leg | About 33 runner-minutes per merge, about 20 merges a day | About 33 runner-minutes a night |

**What ADR 0125 requires.** ADR 0125 § 3.1 makes the CI matrix one of the three consumers of `otp-support.toml`, and § 3.3 relies on Dialyzer running on every supported major "before a release claims both". It does not say how often the matrix runs. The recommendation keeps the matrix and the drift test. It adds one rule so § 3.3 still holds: a release is cut only from a commit whose full-window run is green, and `release.yml` runs the window itself if no such run exists.

**Reason.** The count asked for in BT-6067: in three months the second leg caught **zero** defects that exist on one OTP version only (Evidence 3). It did turn `main` red 23 times for flaky tests, and five more times for a failed toolchain install.

**The trade-off.** Three of those 23 were real races in the runtime (BT-6005, BT-4095, BT-3820). They are not version-specific, but a second leg is a second run under different scheduling, and that is what exposed them. Dropping the leg from `main` loses that second run on every merge. Two things replace part of it: the nightly window run, and running EUnit in a second order before merge (BT-6051, made cheap by decision 3). A version-specific break would be found within a day instead of within the hour. Both are after merge, as today.

**Alternatives.**

- *Keep the full window on every push to `main`.* The safest reading of "`main` is the safety net". Costs about 650 runner-minutes a day for a check that has not fired in three months.
- *Run the full window on every pull request.* Rejected: it adds about 20 runner-minutes to every pull request and BT-4209 removed it for that reason.
- *Run the full window only in the merge queue.* Depends on item 2 of the reserved decisions. If the queue is turned on, this is a reasonable middle.

### 3. EUnit

**Decision.** EUnit runs as several node groups at once, on one runner. Each group is a fresh `erl` node that runs a fixed list of test modules. The groups are started by the node runner inside `eunit-isolation.escript`, so `rebar3` starts once, not once per group. The script can already run a list of modules in one fresh node (`forward --order`) and several nodes at a time (`alone --jobs N`). Running several module lists at a time is a new mode of the same script, not a second runner.

- **The split** is round-robin over the sorted list of test modules. There is no timing file to keep up to date.
- **The number of groups** is the number of cores (four on a CI runner).
- **`just test-runtime` and CI use the same runner.** There is no second, serial way to run EUnit.

**What must be true of the tests first.**

| Condition | State today | Enforced by |
|---|---|---|
| A module passes without state another module left behind | The nightly `alone` mode checks this. It failed on 4 of the last 14 nights, and `reverse` on 2 (Evidence 2.2), so this does not hold yet | `just test-isolation alone` |
| Two nodes on one machine do not collide: no fixed TCP port, no fixed node name, no shared file | The nightly `alone` mode already runs four nodes at a time | The same run |
| A test stops what it starts | 96 hand-written "start if not running" blocks leave this open | BT-6052 |

**Which of the related issues is a precondition.**

- **BT-6052 is.** Grouping changes which module is first to start a shared server. A test that starts a server and leaves it running, or assumes another module started it, breaks when the grouping changes.
- **BT-6051 is not.** It gets easier: with node groups, a second order is a flag on the same runner, not a separate six-minute job.
- **BT-6066 is not.** It is about how tests reach into the runtime, not about how they run.

The gate to switch over: `alone` and `reverse` clean on `main` for seven nights in a row, and BT-6052 merged.

**Reason.** EUnit's time is mostly not CPU. 31% is fixtures and 17% is `rebar3` starting twice (Evidence 2.2). Running the suite in parallel nodes removes the second start and overlaps the waiting. BUnit already runs its classes concurrently and finishes 10,896 tests in 21 seconds.

**Expected result.** One experiment for this ADR: `just test-isolation alone --jobs 4`, which is every module in its own node, four at a time, ran all 325 modules in **238 seconds** with no failure, on the machine where the serial run took 681 seconds (Evidence 2.2). That is the costly end of this design, with 325 node starts. Four node groups start four nodes, so they should do at least as well. The target is EUnit in under four minutes. The implementation issue records before and after.

**Alternatives.**

- *EUnit's own `{inparallel, N}` in one node.* Rejected: the modules share registered names, ETS tables and application state inside one node. That is the leaked-state problem BT-6051 and BT-6052 exist for.
- *One CI job per app (`runtime`, `workspace`, `stdlib`, `compiler`).* Rejected: the apps take 203, 153, 16 and 38 seconds, so the split is uneven, and each job pays its own setup.
- *One node per module (`alone`) as the normal run.* Rejected as the default: about 320 node starts. It stays as the nightly isolation check.
- *Move to Common Test.* Rejected: a rewrite of about 320 test modules for a gain the existing runner already gives.

### 4. Waiting, and a time limit per test

**Decision on waiting.** `beamtalk_test_wait` is the one way an Erlang test waits. No new helper.

| Need | Use |
|---|---|
| Wait for a condition | `beamtalk_test_wait:until/1,2,3`, `value/2` |
| Wait for a process to finish its mailbox | `beamtalk_test_wait:sync/1` |
| Wait for a process to die | `beamtalk_test_wait:dead/1,2` |
| Wait for a class to register | `beamtalk_test_wait:class/1,2` |
| Prove that something does **not** happen | A short fixed wait with a `%% sleep: <why>` note. This is the only allowed use of `timer:sleep` and of a bare `receive ... after N -> ok` |
| Test a timeout path | Pass a short timeout into the code under test. Do not wait for the production default to expire |

The last row is the largest single saving in EUnit. Eighteen tests wait 5 to 10 real seconds each for a default timeout, two minutes in all (Evidence 2.2). Where the code under test cannot take a timeout as an argument, that is a small production change and is worth making.

**Decision on a time limit.** Each layer has a **budget** (what a test should cost; reported) and a **limit** (what fails the run).

| Layer | Budget per test | Limit per test | Over the budget today |
|---|---|---|---|
| Rust, in-process | 1 s | 60 s | 395 tests of 14,092 take 1 s or more, most of them subprocess tests |
| Rust, starts `erlc`, a BEAM node or the `beamtalk` binary | 10 s | 120 s | 40 tests take 10 s or more; one takes 182 s |
| EUnit | 1 s | 5 s (EUnit's own default) | 71 tests take 1 s or more; 18 take 5 s or more |
| BUnit | 0.5 s | 5 s | 16 tests take 0.5 s or more; 3 take 5 s or more |
| EUnit module, tests and fixtures | 10 s | 30 s | 14 modules take 10 s or more; 2 take 30 s or more |

**How the limit is enforced.** By the test framework's own timeout, not by a script that reads timings afterwards. Timing on shared runners is noisy, so each limit is several times its budget.

- nextest: a `slow-timeout` with `terminate-after` on Linux in `.config/nextest.toml`. A test over the limit is a named `TIMEOUT` failure. The file already does this for macOS and Windows.
- EUnit: the default 5 second timeout is the limit. A raised `{timeout, N, ...}` above it needs an entry in an allowlist that may only shrink. There are 347 raised timeouts today; they all start on the list.
- BUnit: a per-test timeout in the runner. It has none today.
- A test that is over its limit today goes on that layer's allowlist with its own limit. The list only shrinks. This is the pattern `banned-patterns-allowlist.txt` already uses.

**How the budget is reported.** Each test job prints its slowest tests in the job summary. `nextest_slowest.py` does this for the platform jobs already. A test over budget is visible to the author and the reviewer. It does not fail the run.

**Owner's call.** Turning on the limits means a pull request can fail because a test is slow, not because it is wrong. Recommended: yes, with the allowlists, because a hung test today is found only when the job's own timeout expires.

**Alternatives.**

- *A script that fails the run when a test exceeds its budget.* Rejected: runner speed varies by a factor of two between runs of the same commit (the nextest run ranged from 11.9 to 18.7 minutes). A tight timing check would be flaky.
- *Explicit sync points in production code instead of polling.* Rejected as a rule: it adds test-only hooks to the runtime. `beamtalk_test_wait:sync/1` already gives a sync point for any OTP process without one. A real sync point is still right where the code has a natural one.
- *No limit, only the report.* Possible. It keeps a slow test from failing a pull request, and gives up catching hangs by name.

### 5. Rust

**Measured first, as asked.** Of the 19.2 minute step: build 4.8 minutes, nextest run 14.3 minutes, doctests 0.1. The hermetic-home step adds 2.2 minutes, 1.7 of them a recompile (Evidence 1.3).

**Decision.** The fast tier runs as nextest partitions of the one archive from decision 1. Three partitions to start.

- **Partition mode `slice:i/N`.** It deals tests round-robin over the whole filtered list, so slow tests spread across shards. The recipes use `count:i/N` today, which nextest documents as deprecated and which buckets per binary.
- **The proof that the shards cover every test once** is `check-rust-platform-partition`, generalised to any filterset. It runs in one shard.
- **Doctests** run in shard 1, as the platform shards already do.
- **The hermetic-home check** runs from the archive in one shard, so it does not recompile.
- **The 182-second test** (`the_construct_matrix_compiles_through_erlc`) is split per construct family, as BT-3888 did for the corpus tier. One test must not set the floor for a shard.
- **The number of shards** is whatever keeps a shard's test time under five minutes. It is one number in the shard table (decision 8).

**Reason.** The run is CPU-bound: 3,097 seconds of test time in 778 seconds on four cores. So more runners give a nearly linear speed-up, and from an archive each extra runner costs about a minute. Three shards bring 14.3 minutes to about 5.

**Alternatives.**

- *Split by crate.* Rejected: two binaries hold 67% of the time. A by-crate split needs a hand-kept list to stay balanced, and that list goes stale.
- *Split fast unit tests from tests that start `erlc` or a BEAM node.* Rejected as the CI split: the in-process tests are a small share (the 6,086 `beamtalk-core` tests take 94 seconds), so one shard would be idle and the other unchanged. It is the right split for the edit loop, and `just test-rust-crate` already serves that.
- *Use nextest test groups to cap the heavy tests.* Not needed: the run already uses all four cores without thrashing.

**Not decided here.** The 28 `cli_release` tests are 15% of Rust test time and drive a full release as a subprocess. Whether they stay in-repo is BT-6049's question. If they go, two shards are enough.

### 6. Layers

**Decision.** Each layer has one purpose. A new test goes in the first row whose purpose it matches.

| Layer | Purpose | Use it by default for | Cost today (Evidence 2) | Where |
|---|---|---|---|---|
| Rust unit, in-process | One compiler function or pass: lexer, parser, analysis, codegen shape | A change to compiler internals | 15 ms a test (`beamtalk-core`) | `crates/*/src`, `#[cfg(test)]` |
| Compiler snapshot | The generated Core Erlang for one case is stable and compiles | A change to what the compiler emits | 2 s a case | `test-package-compiler/cases` |
| Rust corpus tier | State-threading agreement proofs over generated programs | A change to `ThreadedIr` lowering | 36 runner-minutes a run | `*_corpus`, `*agreement*` |
| EUnit | One runtime module's behaviour that only Erlang can reach: process lifecycle, supervision, wire formats, error classes | A change to an Erlang module's internals | 25 ms a test body; 40 ms with fixtures | `runtime/apps/*/test` |
| Bootstrap `.btscript` | The primitives BUnit itself needs | Nothing new, unless it is bootstrap-critical | 0.7 minutes a run | `stdlib/bootstrap-test` |
| **BUnit** | **The language-level contract: what a Beamtalk user sees** | **Any new test of language or stdlib behaviour. This is the default layer** | **4 ms a test to run; 0.4 s a file to compile** | `stdlib/test` |
| REPL protocol | The wire protocol and session state | A change to an op, a binding or a session | 3.2 minutes a run | `tests/repl-protocol/cases` |
| Parity | The same request gives the same answer on REPL, MCP, CLI and LSP | A new or changed operation on a surface | 1.5 minutes a run | `crates/beamtalk-parity-tests` |
| CLI subprocess | Argument parsing, exit codes, output of the real binary | A change to the CLI's own behaviour | 5 s a test | `crates/beamtalk-cli/tests/cli` |
| UAT | The published bundle works in a full environment | Install, release, upgrade, cluster journeys | Outside this repository | ADR 0154 |

**Rules that follow.**

- **Default down.** If a behaviour can be checked at a cheaper layer, check it there. A CLI subprocess test costs about 1,000 BUnit tests.
- **A layer's cost is its budget in decision 4.** A test that needs more belongs one layer up, or needs splitting.
- **Each behaviour has one home layer.** Other layers may pass through it; they do not assert it again.
- **Full-environment behaviour belongs in UAT** (ADR 0154), not in a subprocess test in this repository. BT-6049 applies this to the existing suites.

**What is left to BT-6068.** Which overlaps between two layers are intended, and which are repetition. BT-6068 measures that and will propose a rule per layer pair (for example: EUnit tests an Erlang function's edge cases, BUnit tests the language-level contract once). Those rules will be added to this table by amendment. This ADR does not guess them.

**Alternative.** *Write per-pair overlap rules now.* Rejected: BT-6068 exists because a text comparison cannot find cross-layer repetition. Rules written before its data would be opinion.

### 7. Selection

**Decision.** Selection stays at the level of jobs and suites, by changed path, in the `changes` job. No per-test selection. No new gates now.

**Reason.**

- The gates that exist are already the cheap ones: docs-only, `runtime/` for Dialyzer, the desktop, the VS Code extension, the cluster scenario, the fixture readers.
- The suites that remain depend on each other across the language boundary. The compiler's output is the stdlib's `.beam` files, which EUnit and BUnit load. Rust tests read runtime fixtures and check the runtime's exports. A gate that skips Rust tests for a runtime-only change, or EUnit for a compiler-only change, would be wrong in the cases that matter.
- The gain is small. 7 of the last 50 commits touched only `runtime/`, and 11 touched only `crates/` (Evidence 4). Skipping the Rust shards for the first group would save about 2.5 runner-minutes averaged over all pull requests.
- A gate that skips too much has already turned `main` red (BT-4931: a `runtime/`-only change skipped the learning-guide step).

After decisions 1, 3 and 5, a pull request's wall-clock is the build plus the longest shard. Selection cannot shorten that. It can only save runner-minutes.

**When to look again.** When BT-6068 has per-layer coverage. With it, a gate could be derived from what a suite really reaches, not from a hand-written path list.

**Alternatives.**

- *Per-test selection from a dependency or coverage map.* Rejected for now: nothing produces the map, and a stale map skips tests silently.
- *Gate the Rust shards on `crates/` and the BEAM suites on `runtime/` and `stdlib/`.* Rejected for the cross-boundary reasons above.

### 8. Local

**Decision.** `just ci` and CI read one table. BT-6047 builds it; this ADR says what it holds.

```
group             needs         shards   recipes (run-only forms)
build             -             1        build
lint              -             1        clippy fmt-check lint-repo ...
rust              build         3        run-test-rust
eunit             build         1        run-test-runtime          (node groups inside)
beam              build         1        run-test-stdlib run-test-bunit run-test-examples ...
integration-a     build         1        run-test-repl-protocol run-test-mcp
integration-b     build         1        run-test-integration run-test-parity run-test-learn
corpus            build         2        run-test-corpus           (path-gated)
```

- **CI** turns each row into a job, or a matrix of jobs.
- **`just ci`** builds once, then runs the rows. Rows that are mostly waiting (EUnit's node groups, the integration rows) run beside the CPU-bound Rust row. Rows that boot a workspace get their own ports and epmd port.
- **`just ci-changed`** applies the same path gates as the `changes` job, from the same list.
- **A check in `lint`** fails when `ci.yml` calls a recipe that is not in the table and not on an explicit CI-only list. That check is BT-6047's.

**Target.** On a 4-core machine with a warm build, `just ci-changed` for a change to one crate finishes in 20 minutes. Today the four largest parts alone, run one after another, take 37 minutes cold: build 8.4, Rust 13.1, EUnit 11.4, BUnit 4.1 (Evidence 2.4). The whole of `just ci` was not timed for this ADR; BT-6047 records it before and after.

**What local does not do.** It does not download artifacts, and it does not shard Rust across processes: nextest already uses every core.

**Alternative.** *Leave `just ci` as a flat list and trust CI.* Rejected: BT-6047 lists ten recipes CI calls that `just ci` never reaches, so a green local run does not predict a green CI run.

### 9. Budget

**Target.** For a pull request that touches code, on Linux:

| | Today (median of 20) | Target, stage 1 | Target, stage 2 |
|---|---|---|---|
| Wall-clock, median | 23.1 min | **14 min** | 12 min |
| Wall-clock, 90th percentile | about 28 min | 18 min | 15 min |
| Runner-minutes, median | 86.9 | **75** | 65 |

- **Stage 1** is decisions 1, 3 and 5 (phases 1 to 5 below): build once, EUnit node groups, Rust partitions. It needs no change to what a pull request checks.
- **Stage 2** adds what the owner may or may not approve: `test-install` off the pull request (BT-6049, 9.9 runner-minutes), and the wait and timeout work of decision 4.
- A push to `main` should cost no more than a pull request with every path gate true, plus the corpus tier: about **115 runner-minutes**, against 166 today. That figure assumes the recommendation in decision 2.

**Where the stage 1 numbers come from.** They are estimates from the measured parts, not measurements.

| Job | Today | Stage 1 estimate | Why |
|---|---|---|---|
| `build` | none | 6 | 4.8 build and test compile, 1 to pack and upload |
| Rust shards | 22.4 | 3 × 6 | 14.3 split in three, plus setup and download |
| EUnit | 16.0 | 7.5 | no full build; node groups (4 min of tests, measured locally in the per-module form) |
| `test-beam` | 9.5 | 7.5 | no full build; BEAM part rebuilt on the newest OTP |
| Integration, two jobs | 14.6 | 2 × 6.5 | no build; split so neither is the longest job |
| `lint`, `test-install`, the gated jobs | 22 | 22 | unchanged |
| **Runner-minutes** | **86.9** | **about 72** | |
| **Wall-clock** | **23.1** | **about 13.5** | build, then the longest consumer |

The first implementation issue re-measures over ten runs and corrects the targets if the estimates are off.

**The check that holds it.**

1. **A scheduled budget check.** Once a day a job in `nightly.yml` reads the last 20 successful pull-request runs from the GitHub API, the same way Evidence 1 was produced. It prints the table to the job summary. It fails when the median wall-clock or the median runner-minutes is more than 10% over target. A failure is triaged by `ci-triage.yml`, which already watches the Nightly workflow.
2. **Job timeouts at twice the job's budget.** Today the test jobs have timeouts of 20 to 45 minutes against run times of 10 to 22. A job that doubles fails by name instead of drifting.
3. **The per-test limits of decision 4.**

The script lives in the tool BT-6054 creates, next to `ci_ok`. The targets are two numbers in one checked-in file, changed by pull request.

```
$ just ci-budget
PR runs: 20 (2026-12-20 .. 2026-12-21)
                     median   target   status
wall-clock (min)       15.6     14.0   OVER (+11%)
runner-minutes         73.2     75.0   ok
slowest job: test-rust (2/3)  9.8 min  (budget 6.0)
error: PR wall-clock median is 11% over target. Slowest tests: see the job summary of run 49912345678.
```

**Owner's call.** Recommended: the budget check reports and files an issue; it is not a required check. A timing check that blocks merges would block them on runner weather. The tighter job timeouts do change what fails a pull request, and are listed below for that reason.

**Alternatives.**

- *A required check on each pull request's own duration.* Rejected: one run is too noisy. Queue wait alone ranged from 0 to 12 minutes on `main`.
- *No check, review by eye.* Rejected: that is how the suite reached 23 minutes.

## Prior Art

**Build once, test from an archive.** nextest's archive is built for this: `cargo nextest archive` packs the test binaries, and `cargo nextest run --archive-file` runs them on a machine with the same source revision and no cargo. Gleam's CI builds the `gleam` binary in one job, uploads it as an artifact, and a separate `test-projects` job downloads it to run the language suites. We adopt both ideas.

**Partitioning.** nextest offers `slice:`, `hash:` and `count:`. `slice:` is round-robin over the test list and is the documented recommendation. `count:` is deprecated. Elixir's `mix test --partitions N` splits by file. Bazel shards with `shard_count`. We adopt `slice:`.

**Erlang suites.** `rebar3 eunit` has no parallel or shard flag. EUnit's `{inparallel, N}` runs tests concurrently inside one node. Large Erlang projects split across nodes or jobs instead: RabbitMQ runs its `rabbit` suites as `parallel-ct-set-N` matrix entries, and EMQX runs a matrix of app by suite group with a 30 minute job timeout and a note to split a suite rather than raise the limit. We adopt node-level isolation and the "split, do not raise the limit" rule. We do not adopt Common Test.

**Concurrency inside a suite.** ExUnit's `async: true` runs test modules concurrently and the tests of one module in order. Beamtalk's own BUnit runner does the same per test class. The EUnit decision follows that model one level out: groups of modules in separate nodes.

**OTP matrix.** Elixir runs its full OTP matrix on every pull request and every push. Phoenix does the same with three pairs. Gleam tests one OTP version. Beamtalk's "one on the pull request, the window later" sits between them, and the recommendation here moves "later" from each merge to each night.

**Test sizes and time limits.** Bazel ties a size to a timeout: small 60 s, medium 300 s, large 900 s. Google's sizes are defined by what a test may touch (one process; one machine; several machines), not by time. ExUnit's default per-test timeout is 60 s. We adopt a limit per layer, and the idea that a layer is defined by what it may start.

**Waiting.** *Software Engineering at Google* (chapter 11) says a fixed sleep slows the suite and the better form is to poll for the state with a timeout as the fallback. ExUnit's `assert_receive` defaults to 100 ms. `meck:wait` blocks until a call has happened. `beamtalk_test_wait` is the same idea, already in the repository.

**Artifacts and caches.** GitHub scopes a cache saved by a pull request to that pull request, and caps a repository at 10 GB. Artifacts belong to a run. That is why decision 1 uses artifacts.

Sources are listed under [References](#references).

## User Impact

The usual personas (newcomer, Smalltalk developer, BEAM developer, operator) are users of the language. This ADR changes nothing they see. The people it affects are these.

**A contributor, or an agent session, with an open pull request.** Feedback in about 14 minutes instead of 23. A failed shard names its tests. A slow test shows in the job summary before it becomes a habit. One new thing to learn: a test over its layer's limit fails as a timeout.

**Someone writing a new test.** One table says where it goes and what it may cost. BUnit is the default. A test of a timeout passes a short timeout in. A wait uses `beamtalk_test_wait`.

**Someone running tests locally.** `just ci` means what CI means. `just test-runtime` gets faster without a new command. Recipes keep their names; each gains a run-only form.

**The owner.** Fewer runner-minutes per pull request and per merge. A daily number that says whether the suite is drifting. Six decisions to make, listed below. Fewer red-`main` issues from the second OTP leg if that recommendation is taken, and a day's delay on a kind of failure that has not happened in three months.

**Someone on Windows or macOS.** No change to what runs. A platform with several jobs builds once.

## Steelman Analysis

### Keep one build per job

- **Contributor:** "Each job stands alone. I can re-run one failed job without waiting for a build job, and a broken artifact upload cannot fail seven jobs at once."
- **Owner:** "It is the simplest graph. A build job is a single point of failure in front of everything."
- **Answer.** Both are true. The cost is 17 to 26 runner-minutes on every pull request, and five minutes for every shard added later. A re-run of one job re-downloads; it does not rebuild.

### Keep the full OTP window on every merge

- **BEAM developer:** "A support window is a promise. If OTP 28 breaks, I want to know which merge did it, not which of twenty."
- **Owner:** "The second leg found three real races. It is the cheapest stress test we have."
- **Answer.** Zero version-specific failures in three months is the count the issue asked for. But the second argument is real, and it is why this is the owner's call. A nightly failure across 20 merges is bisected by re-running the leg on a few commits.

### One CI job per EUnit shard

- **Contributor:** "Separate runners cannot collide on ports or files. Node groups on one machine can."
- **Answer.** True, and it is the fallback if the one-runner form proves flaky. It costs a setup and a download per shard. The nightly `alone` run already puts four nodes on one runner.

### No time limits, only reports

- **Someone writing a test:** "A slow test is still a correct test. Failing my pull request for speed is a new way to be blocked by something unrelated to my change."
- **Answer.** The limits are several times the budgets, and existing slow tests are on an allowlist. What a limit catches is a hang, which today costs the whole job's timeout to discover.

### Finer selection

- **Owner:** "Most pull requests touch one area. Running everything for each of them is the waste."
- **Answer.** After sharding, wall-clock no longer depends on it. The saving is a few runner-minutes on about a third of pull requests, and the cost of a wrong gate is a red `main`.

### Tension points

- Wall-clock and runner-minutes pull apart. Building in every shard is the fastest wall-clock and the most runner-minutes. Building once is slower by the length of the build job and far cheaper. This ADR picks build-once.
- "`main` is the safety net" and "`main` costs 166 runner-minutes a merge" cannot both be left alone.
- A strict budget and a noisy runner fleet do not mix. The budget check reports; the limits are loose.

## Alternatives Considered

Each decision above lists its own alternatives. Three were about the whole design.

### Leave it as it is

The suite is green and a pull request gets an answer in 23 minutes. Rejected: BT-6046's other issues and this one exist because the cost is felt daily. About 20 merges a day at 166 runner-minutes each, and every agent session waits out the longest job on each push. The suite also grows: BUnit is the fastest-growing layer and each new file adds compile time to `test-beam`.

### Buy larger runners

Run the same jobs on 8 or 16 cores. Rejected as the first move: the Rust run would speed up, but EUnit's time is waiting and `rebar3` start, and the duplicated builds would remain. It also turns a design problem into a bill.

### Move the heavy suites off the pull request

Run only lint and unit tests before merge, and everything else on `main`. Rejected: the three months of failed `main` runs show what that costs. A red `main` blocks everyone and takes a person to triage.

### Do the small fixes one at a time, without a design

Each of the eight items could be an issue of its own. Rejected: they interact. Sharding without build-once multiplies builds. EUnit groups without BT-6052 multiply flakes. A budget without a baseline is a guess.

## Consequences

### Positive

- A pull request's wall-clock falls from about 23 minutes to about 14, and its runner-minutes from 87 to about 72, with no change to what it checks.
- Adding a shard costs a minute, so the suite can grow without the longest job growing.
- EUnit runs the way BUnit already does, and a second test order before merge becomes cheap.
- There is one table for what CI runs and one for what each layer is for.
- Test time has a number, a target and a check.

### Negative

- The `build` job is a single point of failure in front of every test job. A flaky upload or download fails the run.
- Every test job waits for the build. A job that today starts at once starts about six minutes later.
- More jobs per run. Billed minutes round each job up, and a burst of pull requests waits longer for runners.
- Every test recipe needs a run-only form. That is a wide, mechanical change to the Justfile.
- Per-test limits and allowlists are more files to keep.
- If the OTP recommendation is taken, a version-specific break is found the next morning, not on the merge.

### Neutral

- `ci-ok` stays the one required CI check. Its `needs` list changes as jobs are added.
- The corpus tier, the opt-in labels and the path gates keep their meaning.
- `test-install`, `test-cluster` and the `cli_release` tests are untouched here. BT-6049 decides them.
- Layer-pair overlap rules wait for BT-6068.

## Implementation

High-level order. `/plan-adr` will cut the issues after the owner decides.

| Phase | Work | Size | Depends on | Changes what a pull request checks |
|---|---|---|---|---|
| 0 | Owner decisions (below) | | | |
| 1 | **Proof step.** In a scratch workflow on a branch: build, archive, upload; one job downloads and runs one Rust partition and the BUnit suite with no cargo build. Record upload and download time and anything the archive lacks | S | | No |
| 2 | The shard table and run-only recipes | L | BT-6047, BT-6048, phase 1 | No |
| 3 | `build` job and artifacts; every consumer downloads | M | Phase 2 | No |
| 4 | Rust partitions from the archive; split the 182 s test; hermetic check from the archive | M | Phase 3 | No |
| 5 | EUnit node groups as `just test-runtime` | M | BT-6052; seven clean nights of `alone` and `reverse` | No |
| 6 | Limits: nextest timeouts on Linux, the EUnit timeout allowlist, a BUnit per-test timeout | M | Owner decision 3 | Yes |
| 7 | Timeout-path tests take a short timeout; remaining sleeps reviewed | M | | No |
| 8 | Budget check and tighter job timeouts | S | BT-6054; ten runs measured after phase 4 | Timeouts: yes |
| 9 | OTP window to nightly, and the release rule of decision 2 | S | Owner decision 1 | Changes `main`, not the pull request |
| 10 | Update `docs/development/testing-strategy.md` and `AGENTS.md` § CI Commands | S | Each phase | No |

Phase 1 exists because the whole design rests on one assumption: that the test jobs can run from a downloaded tree. If the proof step finds they cannot, phases 2 to 4 change before any workflow does.

Phase 5 does not depend on phases 1 to 4. It can land first.

Tests of the CI machinery that each phase must keep green or extend: `scripts/ci/test_ci_ok.py` (every job is a `needs` of `ci-ok` and is gated), `scripts/ci/test_merge_queue.py`, `scripts/ci/test_ci_platforms.py` (the shard set), `just check-rust-platform-partition` (shards cover every test once), `just test-workflow-paths` and `just test-cache-keys`.

Affected: `.github/workflows/ci.yml`, `ci-platforms.yml`, `nightly.yml`, `corpus.yml`; `.github/actions/setup-beamtalk`; `Justfile`; `.config/nextest.toml`; `scripts/ci/ci_ok.py` and its tests; `scripts/ci/eunit-isolation.escript`; `runtime/rebar.config.script`; `runtime/apps/beamtalk_stdlib/src/beamtalk_test_case.erl` (per-test timeout); `docs/development/testing-strategy.md`.

**Single sources this design routes through, not around.** The shard table (new, one file, read by CI and by `just ci`). The path-gate list in the `changes` job. `ci_ok.py` for required jobs. The EUnit node runner in `eunit-isolation.escript`. `beamtalk_test_wait`. `nextest_slowest.py`. No rule here is written twice; where CI and the Justfile both need one, they read the table.

### Open questions for the implementation issues

1. **How fast is EUnit in node groups on a CI runner?** One local run of the per-module form took 238 seconds against 681. The node-group form has not been run, and nothing was run on a CI runner.
2. **Does `cargo run --bin beamtalk` inside test recipes have to go?** The run-only forms need a path to a prebuilt binary. The archive holds it; the recipes need a variable for it.
3. **How long do upload and download of 357 MB take on a runner?** Estimated at about a minute in total. Phase 1 measures it.
4. **Can the corpus tier use the archive?** In `ci.yml` (merge queue) yes. `corpus.yml` is a separate workflow and would need its own build job.
5. **Does BUnit's compile time (224 of 245 seconds) deserve its own issue?** It is the largest part of `test-beam` and is outside this ADR's nine questions.

## Decisions reserved to the owner

Each of these changes a required check, or what a green pull request or a green `main` means.

| # | Decision | Recommendation | Trade-off |
|---|---|---|---|
| 1 | Does every push to `main` run every OTP in the window, or does the window run nightly? | Nightly, plus pull requests that touch the OTP window files | Saves about 650 runner-minutes a day. Zero version-specific failures in three months. Loses a second scheduling run per merge, which found three real races |
| 2 | Is the merge queue on? The docs say yes; the API shows no queue run | Decide, then make the docs and the settings agree | With no queue, the corpus tier and the older OTP are first checked after merge. With a queue, each merge waits for one more full run |
| 3 | May a test that exceeds its layer's time limit fail a pull request? | Yes, with a shrinking allowlist for today's slow tests | Catches hangs by name. A slow but correct test can block a merge |
| 4 | Do test jobs get timeouts of twice their budget? | Yes | A job that doubles in length fails instead of drifting. A slow runner can fail a healthy run |
| 5 | Is the budget check required, or report-only? | Report-only; it files an issue through `ci-triage.yml` | Report-only can be ignored. Required would block merges on runner speed |
| 6 | Do `test-install` and `test-cluster` leave the pull request? | BT-6049 decides. Stage 2 of the target assumes yes | Saves 10 to 16 runner-minutes a pull request. A broken install is found after merge |

Not an owner decision, but visible in settings: the list of jobs `ci-ok` needs grows with the build job and the shards. Branch protection does not change, because `ci-ok` is the only CI check it names.

## Migration Path

Nothing changes for users of the language. For contributors:

- Recipe names stay. `just test-runtime`, `just test-rust` and `just ci` keep working at every phase.
- Each phase lands behind `ci-ok` and records wall-clock and runner-minutes before and after in its pull request.
- A test that is over a new limit on the day the limit lands is on the allowlist that day. No test is changed or skipped to make a phase pass.
- Phase 4 can be reverted by pointing `just test-runtime` back at the single-node run.

## References

- Related issues: BT-6067 (this ADR), BT-6046 (epic), BT-6047, BT-6048, BT-6049, BT-6051, BT-6052, BT-6054, BT-6066, BT-6068
- Earlier CI work this builds on: BT-4209 (parallel jobs, one OTP on the pull request), BT-4609 (cache policy, opt-in labels), BT-4677 (`beamtalk_test_wait`), BT-4934 (EUnit isolation), BT-5086 (`ci-ok`), BT-5247 and BT-5915 (merge queue, corpus gate), BT-5771 (nextest shards and the slowest-test report), BT-3888 (corpus tests split so none runs over a minute)
- Related ADRs: [ADR 0014](0014-beamtalk-test-framework.md) (test framework), [ADR 0111](0111-lowered-ir-verifier-for-state-threading.md) (the corpus tier's subject), [ADR 0125](0125-otp-releases-and-upgrade-compatibility.md) (OTP support window), [ADR 0154](0154-uat-external-acceptance-gate-for-full-environments.md) (UAT)
- Evidence: [ADR 0159 Evidence](0159-test-build-split-run-evidence.md)
- Documentation: `docs/development/testing-strategy.md`, `AGENTS.md` § CI Commands and § Opt-in CI labels
- Prior art:
  - nextest: [archiving](https://nexte.st/docs/ci-features/archiving/), [partitioning](https://nexte.st/docs/ci-features/partitioning/), [slow tests and timeouts](https://nexte.st/docs/features/slow-tests/), [JUnit](https://nexte.st/docs/machine-readable/junit/)
  - EUnit: [user's guide](https://www.erlang.org/doc/apps/eunit/chapter.html); rebar3: [EUnit](https://rebar3.org/docs/testing/eunit/)
  - RabbitMQ: [test-make-tests.yaml](https://github.com/rabbitmq/rabbitmq-server/blob/main/.github/workflows/test-make-tests.yaml); EMQX: [run_test_cases.yaml](https://github.com/emqx/emqx/blob/master/.github/workflows/run_test_cases.yaml)
  - Elixir: [ExUnit.Case](https://hexdocs.pm/ex_unit/ExUnit.Case.html), [mix test](https://hexdocs.pm/mix/Mix.Tasks.Test.html), [ci.yml](https://github.com/elixir-lang/elixir/blob/main/.github/workflows/ci.yml); Gleam: [ci.yaml](https://github.com/gleam-lang/gleam/blob/main/.github/workflows/ci.yaml)
  - Bazel: [test encyclopedia](https://bazel.build/reference/test-encyclopedia); *Software Engineering at Google*, [chapter 11](https://abseil.io/resources/swe-book/html/ch11.html)
  - GitHub Actions: [dependency caching](https://docs.github.com/en/actions/reference/workflows-and-actions/dependency-caching), [upload-artifact](https://github.com/actions/upload-artifact)
