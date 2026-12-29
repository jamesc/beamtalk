# ADR 0159: How Tests Are Built, Split and Run in CI and Locally

## Status
Accepted (2026-12-12)

The measurements are in a companion file, [ADR 0159 Evidence](0159-test-build-split-run-evidence.md). Section numbers below such as "Evidence 1.3" point into it.

## Context

### The problem

The test suites are slow, and the fixes so far have been piecemeal. This ADR sets one design for how tests are built, split and run (BT-6067).

A pull request that touches code takes a median of **23.1 minutes** of wall-clock and **86.9 runner-minutes** (20 recent runs). A push to `main` takes 26.1 minutes and 130 runner-minutes, plus 36 more for the corpus tier, about **166 runner-minutes per merge** (Evidence 1.1). `main` took about 20 merges a day over the last three months.

The cause is how the tests are run, not how many there are. Exact duplicate tests are rare: about 126 of 33,000 by BT-6067's count.

### What the measurements show

**1. The same build runs in every job.** Each job that needs the compiler, the runtime and the stdlib runs `just build` itself: 4.2 to 4.5 minutes with a warm cache. A pull request does this in four jobs every time and in up to six. That is 17 to 26 runner-minutes of identical work. A push to `main` does it in nine jobs, about 40 of its 130 runner-minutes (Evidence 1.3).

**2. The longest job is one unsplit Rust run.** `test-rust` takes 22.4 minutes. Inside it, the build is 4.8 minutes and the nextest run is 14.3 minutes. A further 1.7 minutes recompiles one crate for the hermetic-home check (Evidence 1.3).

**3. A few Rust tests hold most of the time.** 200 of the 14,092 tests take 67% of the test time. 250 tests that drive the `beamtalk` binary as a subprocess take 40%. The 28 `cli_release` tests alone take 15%. One test takes 182 seconds. The 6,086 unit tests of `beamtalk-core` take 3% (Evidence 2.1).

**4. EUnit runs in one node, in one fixed order.** It takes 11.2 minutes. Only 52% of that is test bodies. 31% is fixture setup and teardown, and 17% is starting `rebar3` twice. Eighteen tests wait for a real 5 to 10 second timeout to expire; together they take two minutes (Evidence 2.2).

**5. BUnit is slow to compile and fast to run.** The 10,896 tests run in 21 seconds, because test classes already run concurrently. The other 224 of its 245 seconds compile the 551 test files (Evidence 2.3).

**6. The second OTP version has caught no version-specific bug in three months.** `main` runs `test-beam`, `test-runtime` and `test-dialyzer` on OTP 28 and OTP 29. In 182 failed `main` runs, a test step failed on one leg and passed on the other 23 times. None of the 23 was a defect of one OTP version. Twenty-one were races or timing assumptions, one was a starved runner and one is unknown (Evidence 3).

### Three facts about the current state

- **A pull request already runs one OTP version.** `test-beam`, `test-runtime` and `test-dialyzer` run only the newest OTP in the window on a pull request (BT-4209). The full window runs after merge, on the push to `main`.
- **A wait helper already exists.** `beamtalk_test_wait` (BT-4677) polls every 5 ms with a budget in milliseconds, and is called 489 times. 71 `timer:sleep` calls remain, each with the `%% sleep: <why>` note the banned-pattern lint requires. So the open matter is the remaining waits and a time limit, not a new helper.
- **There is no merge queue yet.** `docs/development/testing-strategy.md` § Merge queue says `main` is merged through a queue that runs the full OTP window and, when the path gate matches, the corpus tier. `ci.yml` has a `merge_group` trigger, a `test-corpus` job for it, and a gate script (`scripts/ci/corpus-gate.sh`, BT-5915) wired to it. None of that has ever run. The GitHub API lists no `merge_group` run of `ci.yml` or of `claude-review-queue.yml`, at any date. The repository's only ruleset is disabled and has no merge-queue rule. Branch protection requires `ci-ok` and `Claude BeamTalk Review`. So today a pull request merges on one OTP version and without the corpus tier, and both are first checked on `main`. A public repository in an organization can use a merge queue, which a personal account cannot, and the repositories are moving to the `beamtalk-lang` organization (BT-6069). Until that move the queue machinery is dormant and the docs that describe a working queue are wrong.

### What already exists, so this ADR does not duplicate it

| Thing | Where | Used here for |
|---|---|---|
| One required check that every job feeds | `ci-ok`, `scripts/ci/ci_ok.py` | Stays the only CI check branch protection requires |
| Path gates, computed once | the `changes` job in `ci.yml` | Decision 7 |
| Shared Rust cache, saved from `main` only | `setup-beamtalk`, `shared-key: linux-test` (BT-4609) | Input to the one build job |
| nextest partitions and a proof that shards cover every test once | `test-rust-platform-shard`, `check-rust-platform-partition` (BT-5771) | Decision 5 |
| A runner that starts EUnit modules in fresh nodes, several at a time | `scripts/ci/eunit-isolation.escript` (BT-4934) | Decision 3 |
| The shared waiter | `beamtalk_test_wait` (BT-4677) | Decision 4 |
| A report of the slowest nextest binaries and tests | `scripts/ci/nextest_slowest.py` (BT-5771) | Decision 9 |
| Allowlists with a reason per entry | `scripts/ci/banned-patterns-allowlist.txt` | Decision 4 (raised EUnit timeouts) |
| Concurrent test classes | `beamtalk test --jobs` | The model for EUnit |
| The external acceptance gate | ADR 0154, beamtalk-uat | The top layer in decision 6 |

### Related work this ADR builds on and does not repeat

All are under epic BT-6046 unless noted.

| Issue | What it does | How this ADR relates |
|---|---|---|
| BT-6047 | `just ci` runs what CI runs, with independent groups in parallel | Does the mechanics of decision 8. This ADR sets its target and the one table it reads |
| BT-6049 | Retire in-repo suites that UAT covers; move `test-install` and `test-cluster` off the pull request | Owns that change to required checks. This ADR gives its timing: `test-install` is 9.9 runner-minutes per pull request and the `cli_release` tests are 15% of Rust test time |
| BT-6051 | Catch EUnit order dependence before merge | Becomes cheap once EUnit runs in node groups (decision 3) |
| BT-6052 | One `ensure_server` helper, symmetric start and stop | A precondition of decision 3 |
| BT-6054 | One typed tool for the CI gating scripts | Home for the shard table and the budget check |
| BT-6066 | Classify tests that reach into runtime internals | Not a precondition. It lowers the cost of later runtime changes, not of this design |
| BT-6068 | Research: the same behaviour tested at several layers | Will propose layer-pair rules. Decision 6 leaves a slot for them |

### Constraints

- This ADR changes no workflow, recipe or test. It is the design the implementation issues will follow.
- The corpus tier and the opt-in labels (`ci:corpus`, `ci:core-diff`, `ci:uat`, `ci:all-platforms`) keep their meaning.
- `ci-ok` stays the single CI check that branch protection requires.
- A test is never skipped, disabled or quarantined to meet a time target.

## Decision

The short form:

1. Split first, with each shard building for itself. Then build once and download, if a proof step shows it works and what it saves.
2. A pull request and a push to `main` run one OTP version. The full window runs nightly.
3. EUnit runs as several node groups in parallel, on one runner.
4. `beamtalk_test_wait` is the only way to wait. Every layer gets a per-test budget, which is reported, and each framework gets one hard timeout that fails the pull request.
5. The Rust fast tier runs as nextest partitions.
6. Each layer has a stated purpose, a default use and a cost.
7. Selection stays at the job level. No per-test selection.
8. `just ci` reads the same table as CI.
9. A pull request should take 14 minutes and 78 runner-minutes. A scheduled check reports against that; it does not block.

10. The merge queue is turned on after the move to the `beamtalk-lang` organization. Until then the corpus tier runs on a push to `main` and by label; after, in the queue.

The sections below give each decision, the alternatives and the reason. Several of these decisions change a required check, or what a green pull request or a green `main` means. They are collected in [What these decisions change about a green run](#what-these-decisions-change-about-a-green-run).

### 1. Build once

**Decision.** In two steps, in this order.

**Step A: split, and let each shard build.** The Rust run and the integration job are split into shards (decisions 5 and 8). EUnit runs in node groups (decision 3). Every job still runs `just build` from the shared Rust cache, as today. Nothing else about the workflow changes.

**Step B: build once.** One job per operating system builds. The other jobs download what it built and do not build. Step B lands only after a proof step (Implementation, phase 3) shows that the test jobs can run from a downloaded tree, and measures what it saves.

**Why this order.** The two steps buy different things.

| | Wall-clock | Runner-minutes | Risk |
|---|---|---|---|
| Today | 23.1 min | 86.9 | |
| After step A (estimate) | about 12.5 min | about 97 | Low: more copies of jobs that exist |
| After step B (estimate) | about 13.5 min | about 75 | Higher: artifacts, run-only recipes, a job in front of everything |

Step A cuts the wait almost in half. It costs about 10 more runner-minutes, because each new shard repeats the 4.3 minute build. Step B takes about 20 runner-minutes back, and gives up about a minute of wall-clock, because every test job now waits for the build job. Each step can be judged on its own numbers. If the proof step finds that step B saves less than it costs in machinery, the design stops at step A.

Both steps are done, in this order: split first, then the proof step, then build-once.

**What step B publishes.** Three artifacts with `actions/upload-artifact`, each a tar archive. A tar archive is needed because the action keeps neither symlinks nor file modes, and `runtime/_build` holds relative symlinks.

| Artifact | Contents | Size | Used by |
|---|---|---|---|
| `rust-tests` | The nextest archive: every test binary, and the binaries the integration tests run | 357 MB (Evidence 2.4); 349 MB measured, uploaded with `compression-level: 0` (BT-6085) | Rust shards, integration jobs |
| `bins` | `beamtalk`, `beamtalk-compiler-port`, `beamtalk-exec`, `beamtalk-lsp`, `beamtalk-mcp` from a plain `cargo build --bins` | 261 MB tar, 68 MB uploaded (BT-6085) | **Every job that runs a test**: EUnit, BUnit, examples, cluster, **and the Rust shards and integration jobs**, which need the helper binaries in `target/debug` (proof step) |
| `beam` | `runtime/_build`, the stdlib `ebin`, `runtime/.rebar3-compile.lock` | 19 MB tar, 8.6 MB uploaded (BT-6085; the 29 MB figure was an estimate; no example corpus lives outside `target/`) | Every job that starts a BEAM node, **and the Rust shards** (the CLI subprocess tests read the stdlib `ebin`) |

`bins` is separate from `rust-tests` for a reason. The archive's binaries are built the way `--all-targets` builds them, with the dev-dependency `test` features on (the leak BT-4749 guards against). `just test-bunit` and `just build-stdlib` use `cargo run --bin beamtalk` today, which builds without those features. BUnit must keep testing the binary that ships.

```yaml
# Sketch only. The implementation issue writes the real workflow.
build:
  steps:
    - uses: ./.github/actions/setup-beamtalk     # restores main's shared Rust cache
    - run: just build
    - run: just verify-generated-builtins check-cli-reference   # checks tied to the build, see below
    - run: cargo test --doc                                     # doctests need the full target dir
    - run: cargo nextest archive --lib --bins --tests --examples --archive-file rust-tests.tar.zst
    - uses: actions/upload-artifact   # rust-tests, bins, beam: retention 3 days

test-rust:
  needs: build
  strategy: { matrix: { shard: [1, 2, 3] } }
  steps:
    - uses: actions/checkout          # nextest needs the same revision's sources
    - uses: actions/download-artifact
    - run: just run-test-rust --archive rust-tests.tar.zst --partition slice:${{ matrix.shard }}/3
```

**The key.** There is none. An artifact belongs to its workflow run, and a run is one commit. Nothing can be stale and nothing is shared between pull requests. The shared Rust cache stays as it is, as the build job's input: saved from `main` only, restored by pull requests.

**One `beam` artifact, built on the bottom of the window.** ADR 0125 § 3.1 already settles this for releases: the toolchain's artifacts are built on `min-major`, which is the `.tool-versions` pin, because a `.beam` file loads on the release that built it and on later ones. "Per-major artifacts are unnecessary." The build job follows the same rule. A leg on a newer OTP runs the min-major `.beam` files on its own OTP. It compiles only what belongs to the leg: the EUnit test profile and the Dialyzer PLT. That is the combination that ships (built on 28, run on 29), and no pull request tests it today. What it no longer tests on a pull request is compiling the runtime and the stdlib *with* the newer OTP. The nightly window run (decision 2) keeps doing that with a native build.

**What must be true for a job to run from a download.** These are the things the proof step checks. Each was found by reading the recipes, not by running them.

- **Run-only recipes.** Today a test recipe depends on `build-stdlib` and calls `cargo run`. Each gets a run-only form that takes the built tree as given and never calls `cargo build`, `build-stdlib` or `rebar3 compile`. Both `rebar3` and the stdlib build decide staleness by file time, and a downloaded tree has fresh times, so a run-only recipe that called them would rebuild. `just test-x` stays as "build, then run" for local use. BT-6047 and BT-6048 own the recipe changes.
- **Binaries at their built paths.** Tests find binaries through paths fixed at compile time (`env!("CARGO_BIN_EXE_...")`), and the runtime looks for `target/debug/beamtalk-compiler-port`. So the archive is extracted into the checkout (`--extract-to`), not into a temporary directory, and `bins` is unpacked to `target/debug/`.
- **Suites that are not nextest runs.** `test-repl-protocol`, `test-parity` and `test-integration` are `cargo test ... -- --ignored`, two of them with `--test-threads=1`, and the parity tests share one workspace per process. nextest runs each test in its own process, which would boot a workspace per test. Their run-only forms run the archived test binary directly with the same libtest flags.
- **Doctests.** nextest cannot run them, and `cargo test --doc` needs the full target directory. They run in the build job.
- **Checks tied to the build.** `verify-generated-builtins` diffs files that `build-stdlib` rewrites in place. In a job that only downloads, those files equal `HEAD` and the check passes without checking. It moves to the build job, with `check-cli-reference`. (Amended by BT-6158: the build half of `dialyzer-specs` compiles the stdlib itself, so it runs over the downloaded build in `test-integration-b`.)

**Windows and macOS.** Step A is how macOS already runs (two shards, each builds). Step B applies there the same way: where a platform has more than one job, one builds and the others download. Artifacts are never shared across operating systems. A platform with one job does not change.

**What keeps its own build, on purpose.**

- `test-install` builds the runtime from a clean checkout with no `runtime/_build` cache. That is its point (BT-4119).
- `lint` compiles for clippy, which is a different cargo invocation.
- `check-release-build` uses the release profile.

**Alternatives.**

- *Keep one build per job for good (stop at step A).* A real option, and the fallback if the proof step fails. It keeps every job independent. It costs about 20 runner-minutes on each pull request and five minutes for each shard added later.
- *Go straight to build-once.* Rejected: it puts the riskiest change first and hides which change bought what.
- *A compiler cache (sccache) in every job.* Rejected: the shared Rust cache already covers the dependencies. The 3.0 minutes that remain compile the workspace's own crates, which change on every pull request, so a compiler cache would miss them too. It also does nothing for the stdlib build.
- *Publish through `actions/cache` keyed on the commit.* Rejected: a cache saved from a pull request is scoped to that pull request and counts against the repository's 10 GB cap. BT-4609 already had to stop per-PR cache saves for that reason.
- *A `beam` artifact per OTP version.* Rejected: ADR 0125 already rules it unnecessary, and every OTP-sensitive job on a pull request runs the newer OTP, so none of them could have used the one the build job made.

### 2. OTP matrix

**Decision, unchanged part.** A pull request runs the BEAM suites (`test-beam`, `test-runtime`, `test-dialyzer`) on the newest OTP in the support window, and every other job on the OTP in `.tool-versions`. This is today's rule (BT-4209). Between them a pull request touches both versions of a two-version window.

**Decision.** A push to `main` runs one OTP version, the same as a pull request. The full window runs once a night. It also runs on any pull request that changes `otp-support.toml`, `.tool-versions` or `runtime/rebar.config*`.

| | Today | This ADR |
|---|---|---|
| Pull request | Newest OTP for the BEAM suites | Same |
| Push to `main` | Every OTP in the window | Same as a pull request, every path gate true |
| Nightly | Does not cover the older OTP on Linux | Every OTP in the window |
| Cost of the extra leg | About 33 runner-minutes per merge today, about 17 once jobs stop building (decision 1, step B). About 20 merges a day | The same, once a night |

**What each channel promises after this.**

| Channel | Has passed |
|---|---|
| A merged pull request, and `main` at any commit | The BEAM suites on the newest OTP in the window; every other suite on the `.tool-versions` OTP |
| An edge build (`edge.yml`, every merge) | The same as `main`. **It has not been tested on the older OTP.** A user on the older OTP may be the first to run it there |
| A nightly build | The full window, for the commit the nightly ran on |
| A release | The full window, for the release commit |

**What ADR 0125 requires.** ADR 0125 § 3.1 makes the CI matrix one of the three consumers of `otp-support.toml`, and § 3.3 relies on Dialyzer running on every supported major "before a release claims both". It does not say how often the matrix runs. This decision keeps the matrix and the drift test. It adds one rule so § 3.3 still holds: a release is cut only from a commit whose full-window run is green, and `release.yml` runs the window itself if no such run exists. `edge.yml` says today that it needs no test matrix because "every push to `main` already passed ci.yml". That sentence stays true, but it now means one OTP version. `edge.yml`'s comment and the edge channel's description are changed to say what the table above says.

**Reason.** In three months the second leg caught **zero** defects that exist on one OTP version only (Evidence 3). It did turn `main` red 23 times for flaky tests, and five more times for a failed toolchain install.

**The trade-off.** Three of those 23 were real races in the runtime (BT-6005, BT-4095, BT-3820). They are not version-specific, but a second leg is a second run under different scheduling, and that is what exposed them. Dropping the leg from `main` loses that second run on every merge. Two things replace part of it: the nightly window run, and running EUnit in a second order before merge (BT-6051, made cheap by decision 3). A version-specific break would be found within a day instead of within the hour. Both are after merge, as today. A nightly failure has up to a day of merges behind it. `ci-triage.yml` files the issue but re-runs nothing, so whoever picks the issue up finds the merge by re-running the leg on a few commits.

**Alternatives.**

- *Keep the full window on every push to `main`.* The safest reading of "`main` is the safety net". Costs about 650 runner-minutes a day today, and about 340 after step B, for a check that has not fired in three months.
- *Run the full window on every pull request.* Rejected: it adds about 20 runner-minutes to every pull request and BT-4209 removed it for that reason.
- *Run the full window in the merge queue.* Not available until the queue is on. Once it runs, this is the cheapest way to get the window before merge (about 17 runner-minutes per queue run after step B). It is listed under the open questions.

### 3. EUnit

**Decision.** EUnit runs as several node groups at once, on one runner. Each group is a fresh `erl` node that runs a fixed list of test modules. The groups are started by the node runner inside `eunit-isolation.escript`, so `rebar3` starts once, not once per group. The script can already run a list of modules in one fresh node (`forward --order`) and several nodes at a time (`alone --jobs N`). Running several module lists at a time is a new mode of the same script, not a second runner.

- **The split** is by a hash of the module name, modulo the number of groups. There is no timing file to keep up to date, and adding a test module does not move any other module to a different group.
- **The set of modules** is the one `rebar.config.script` already computes for `rebar3 eunit` (`eunit_tests`, with its `EunitApps` and `EunitExcluded`). The script discovers modules its own way today, with its own copy of the discovery pattern, and its app list leaves out `beamtalk_test_support`. The two sets differ: 14,354 cases in the `rebar3` run against 14,463 in the `alone` run (Evidence 2.2). The node-group mode reads the one generated set, so no module is dropped or added by the switch.
- **The number of groups** is the number of cores (four on a CI runner). **Update (2026-12-27):** on Windows it is one fewer: with four nodes on the four-core runner, tests ran into EUnit's limit of 5 s.
- **`just test-runtime` on Linux and macOS, and Linux CI, use this runner.** Three callers keep `rebar3 eunit` in one node, and that is deliberate: the Windows recipe (the script is Unix-only), `coverage-runtime` (cover needs one node) and `test-runtime-paths` (six modules). They read the same module set. **Update (BT-7231):** `coverage-runtime` uses the node groups too: each node exports its own cover data and the recipe merges it, because the one-node run under cover had outgrown the nightly's time limit. **Update (2026-12-27):** Windows uses them too, for the same reason: in one node the suite took 47 of the 100 minutes of the nightly's Windows job.
- **Each node gets its own working directory** for the files the test `sys.config` writes by relative path, such as `beamtalk_test_warnings.log`. CI uploads them all on failure.

**What must be true of the tests first.**

| Condition | State today | Enforced by |
|---|---|---|
| A module passes without state another module left behind | The nightly `alone` mode checks this. It failed on 4 of the last 14 nights, and `reverse` on 2 (Evidence 2.2), so this does not hold yet | `just test-isolation alone` |
| Two nodes on one machine do not collide: no fixed TCP port, no fixed node name, no shared file | Partly shown. The nightly `alone` mode runs four nodes at a time, but mostly neighbours in sorted order. The distribution tests use unique node names and a private epmd. The warnings log is a shared file today (fixed above) | A shadow run of the node-group mode itself |
| A test stops what it starts | 96 hand-written "start if not running" blocks leave this open | BT-6052 |

**Which of the related issues is a precondition.**

- **BT-6052 is.** Grouping changes which module is first to start a shared server. A test that starts a server and leaves it running, or assumes another module started it, breaks when the grouping changes.
- **BT-6051 is not.** It gets easier: with node groups, a second order is a flag on the same runner, not a separate six-minute job.
- **BT-6066 is not.** It is about how tests reach into the runtime, not about how they run.

The gate to switch over: BT-6052 merged; `alone`, `reverse` and `random` clean on `main` for seven nights in a row; and the node-group mode itself run in shadow (nightly, or as a step that cannot fail the pull request) for at least twenty runs with no failure the serial run does not also show.

**Update (2026-12-23, BT-6084): switched without the gate, by decision of the owner**, because the runs show the gain (on the same CI runner 1234 s in one node and 341 s in node groups on 2026-12-23) and the serial run had reached its job limits in the nightly (BT-7020). The gate was not met: the node groups had failed twice on 2026-12-22, once on a test title with a unique name in it (fixed before the switch) and once on a test that raced its peer (fixed with it). The one-node run stays in the nightly (`eunit-one-node`), and a failure is fixed at its cause.

**Reason.** EUnit's time is mostly not CPU. 31% is fixtures and 17% is `rebar3` starting twice (Evidence 2.2). Running the suite in parallel nodes removes the second start and overlaps the waiting. BUnit already runs its classes concurrently and finishes 10,896 tests in 21 seconds.

**Expected result.** One experiment: `just test-isolation alone --jobs 4`, which is every module in its own node, four at a time, ran all 325 modules in **238 seconds** with no failure, on the machine where the serial run took 681 seconds (Evidence 2.2). That is one local run. It is not a promise. Four fixed groups start 4 nodes, not 325, which helps; but `alone` hands modules to whichever node is free, and fixed groups wait for the slowest group, which hurts. On CI the nightly `alone` step, build included, takes 8.0 to 14.8 minutes. The estimate used in decision 9 is four to six minutes of EUnit on a runner. The shadow run gives the real number.

**Alternatives.**

- *EUnit's own `{inparallel, N}` in one node.* Rejected: the modules share registered names, ETS tables and application state inside one node. That is the leaked-state problem BT-6051 and BT-6052 exist for.
- *One CI job per app (`runtime`, `workspace`, `stdlib`, `compiler`).* Rejected: the apps take 203, 153, 16 and 38 seconds, so the split is uneven, and each job pays its own setup.
- *One node per module (`alone`) as the normal run.* Rejected as the default: about 320 node starts. It stays as the nightly isolation check.
- *Move to Common Test.* Rejected: a rewrite of about 320 test modules for a gain the existing runner already gives.

### 4. Waiting, and time per test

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

**Decision on time.** Two separate things: a budget, which is reported, and a timeout, which fails.

**Budgets are for reading.** Each test job prints its slowest tests in the job summary. `nextest_slowest.py` does this for the platform jobs already; EUnit and BUnit get the same. A test over budget is visible to the author and the reviewer. It does not fail the run.

| Layer | Budget per test | Over the budget today |
|---|---|---|
| Rust, in-process | 1 s | 395 tests of 14,092 take 1 s or more, most of them subprocess tests |
| Rust, starts `erlc`, a BEAM node or the `beamtalk` binary | 10 s | 40 tests take 10 s or more; one takes 182 s |
| EUnit | 1 s | 71 tests take 1 s or more; 18 take 5 s or more |
| BUnit | 0.5 s | 16 tests take 0.5 s or more; 3 take 5 s or more |
| EUnit module, tests and fixtures | 10 s | 14 modules take 10 s or more; 2 take 30 s or more |

**Timeouts are the framework's own, one per framework.** Timing on shared runners is noisy, so each is far above its budget and there are few of them.

- **nextest:** one `slow-timeout` with `terminate-after` for Linux in `.config/nextest.toml`, at 120 seconds. A test over it is a named `TIMEOUT` failure. The file already has this for macOS and Windows. The 182-second test is split first (decision 5). There is one value, not one per kind of Rust test: the two kinds cannot be told apart without a hand-kept list.
- **EUnit:** the default 5 second timeout stays the rule. A raised `{timeout, N, ...}` needs an entry in an allowlist, with a one-line reason. There are 347 today; they all start on the list. The list may grow through review: a test that boots a peer node needs 15 seconds and cannot be split below 5.
- **BUnit:** a per-test timeout in the runner. It has none today.

A test that runs past its framework's timeout fails the pull request. That means a pull request can fail because a test is slow, not because it is wrong. The reason to accept that: a hung test today is found only when the whole job's timeout expires.

**Alternatives.**

- *A script that fails the run when a test exceeds its budget.* Rejected: runner speed varies by a factor of two between runs of the same commit (the nextest run ranged from 11.9 to 18.7 minutes). A tight timing check would be flaky.
- *Explicit sync points in production code instead of polling.* Rejected as a rule: it adds test-only hooks to the runtime. `beamtalk_test_wait:sync/1` already gives a sync point for any OTP process without one. A real sync point is still right where the code has a natural one.
- *A limit per layer with allowlists that may only shrink.* Rejected: EUnit has no module-level timeout to enforce one with, some tests are slow by nature, and it is several files to keep for what one timeout per framework already catches.
- *No timeout, only the report.* Possible. It keeps a slow test from failing a pull request, and gives up catching hangs by name.

### 5. Rust

**Build and test time, measured apart.** Of the 19.2 minute step: build 4.8 minutes, nextest run 14.3 minutes, doctests 0.1. The hermetic-home step adds 2.2 minutes, 1.7 of them a recompile (Evidence 1.3).

**Decision.** The fast tier runs as nextest partitions. Three were tried first; measurement (below) moved it to four. In step A of decision 1 each partition builds; in step B they share the archive.

- **Partition mode `slice:i/N`.** It deals tests round-robin over the whole filtered list, so slow tests spread across shards. The macOS platform shards and the corpus tier use `count:i/N` today, which buckets per binary; nextest's documentation recommends `slice:`. The Linux `test-rust` job was not partitioned before BT-6076; it now uses `slice:`.
- **The proof that the shards cover every test once** is `check-rust-partition FILTERSET MODE N`, the old `check-rust-platform-partition` generalised to any filterset and mode; `check-rust-platform-partition` (macOS, `count:`) and `check-rust-linux-partition` (`slice:`) both call it. It runs in one shard.
- **Doctests** run in shard 1 while shards build (step A), and in the build job once they do not (step B).
- **The hermetic-home check** runs in one shard. In step B it runs from the archive, so it does not recompile.
- **The 182-second test** (`the_construct_matrix_compiles_through_erlc`) is split per construct family, as BT-3888 did for the corpus tier. One test must not set the floor for a shard.
- **The number of shards** is whatever keeps a shard's test time under five minutes. It is one number in the shard table (decision 8).

**Reason.** The tests' own times add up to 3,097 seconds and the run took 778, so four tests were running at any moment: nextest's four slots stayed full. Splitting the list across three runners was the first estimate: a third of the work each, about 5 minutes instead of 14.3. Measurement replaced it (below): three runners took 5.8 minutes of tests each, so the count is four.

**Measured (BT-6076).** One unsharded fast-tier run on a CI runner (4 cores, 16 GB), with the default 4 test threads and with `--test-threads 8`: the 8-thread nextest run took 1,097 s; the default-thread step, which includes a rebuild, took 1,138 s. A second 8-thread run on the same runner took about 800 s, so run-to-run noise (about 35%) is larger than any effect of the thread count. The suite is CPU-bound; more threads on one runner buy nothing reliable, and the answer to open question 1 is to shard. Three `slice:i/3` shards ran 4,721, 4,720 and 4,720 tests in 347, 348 and 342 s of nextest, so `slice:` balances well. That is 5.8 minutes of tests per shard, over the five-minute aim, so the count is four. Four `slice:i/4` shards (one PR run) ran 3,542, 3,542, 3,541 and 3,541 tests in 260, 247, 163 and 145 s of nextest, all under five minutes; `slice:` deals by test count, not time, so the time per shard is uneven (the `cli` and `compiler_tests` binaries land in shards 1 and 2). The jobs took 11.3, 11.1, 8.0 and 7.6 minutes: 3.7 to 5.4 minutes of `just build`, then the tests. Shard 1 also runs the hermetic-home check (2.2 minutes with its recompile) and the doctests; it saves the Rust cache. That is 38.0 runner-minutes and 11.3 minutes of wall-clock for the Rust tier, against 22.4 for the unsharded job, which was also the longest job. The ten-run measurement the issue asks for is made after this lands; the step A column below is corrected from it.

**Alternatives.**

- *Split by crate.* Rejected: two binaries hold 67% of the time. A by-crate split needs a hand-kept list to stay balanced, and that list goes stale.
- *Split fast unit tests from tests that start `erlc` or a BEAM node.* Rejected as the CI split: the in-process tests are a small share (the 6,086 `beamtalk-core` tests take 94 seconds), so one shard would be idle and the other unchanged. It is the right split for the edit loop, and `just test-rust-crate` already serves that.
- *More test threads on one runner, with nextest test groups to cap the heavy tests.* Not rejected: it is the measurement above. If it works it lowers the shard count.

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
- **Full-environment behaviour belongs in UAT** (ADR 0154), not in a subprocess test in this repository, *once BT-6049 has named the UAT test that covers it*. UAT blocks promotion, not merge, so moving a check there moves it from before merge to after. That is a change to what a green pull request means, and BT-6049 lists each such move. Until then the in-repo test stays.

**What is left to BT-6068.** Which overlaps between two layers are intended, and which are repetition. BT-6068 measures that and will propose a rule per layer pair (for example: EUnit tests an Erlang function's edge cases, BUnit tests the language-level contract once). Those rules will be added to this table by amendment. This ADR does not guess them.

**Alternative.** *Write per-pair overlap rules now.* Rejected: BT-6068 exists because a text comparison cannot find cross-layer repetition. Rules written before its data would be opinion.

### 7. Selection

**Decision.** Selection stays at the level of jobs and suites, by changed path, in the `changes` job. No per-test selection. No new gates now.

**Reason.**

- The gates that exist are already the cheap ones: docs-only, `runtime/` for Dialyzer, the desktop, the VS Code extension, the cluster scenario, the fixture readers.
- The suites that remain depend on each other across the language boundary. The compiler's output is the stdlib's `.beam` files, which EUnit and BUnit load. Rust tests read runtime fixtures and check the runtime's exports. A gate that skips Rust tests for a runtime-only change, or EUnit for a compiler-only change, would be wrong in the cases that matter.
- The gain is small. 7 of the last 50 commits touched only `runtime/`, and 11 touched only `crates/` (Evidence 4). Skipping the Rust shards for the first group would save about 2.5 runner-minutes averaged over all pull requests.
- A gate that skips too much has already turned `main` red (BT-4931: a `runtime/`-only change skipped the learning-guide step).

After decisions 1, 3 and 5, a pull request's wall-clock is the build plus the longest shard's tests. Selection cannot shorten that. It can only save runner-minutes.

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
integration-a     build         1        run-test-repl-protocol
integration-b     build         1        run-test-mcp run-test-integration run-test-parity run-test-learn run-test-stdlib-docs
corpus            build         2        run-test-corpus           (path-gated)
```

- **CI** turns each row into a job, or a matrix of jobs.
- **`just ci`** builds once, then runs the rows. Rows that are mostly waiting (EUnit's node groups, the integration rows) run beside the CPU-bound Rust row. Rows that boot a workspace get their own ports and epmd port.
- **`just ci-changed`** applies the same path gates as the `changes` job, from the same list.
- **A check in `lint`** fails when `ci.yml` calls a recipe that is not in the table and not on an explicit CI-only list. That check is BT-6047's.

**Target.** On a 4-core machine with a warm build, `just ci-changed` finishes in 20 minutes when the corpus gate does not match. When it matches (a change to a compiler crate), the corpus tier adds its own 10 minutes or so; it is CPU-bound like the Rust tier and cannot overlap it. Today the four largest parts alone, run one after another, take 37 minutes cold: build 8.4, Rust 13.1, EUnit 11.4, BUnit 4.1 (Evidence 2.4). The whole of `just ci` has not been timed; BT-6047 records it before and after.

**What local does not do.** It does not download artifacts, and it does not shard Rust across processes: nextest already uses every core.

**Alternative.** *Leave `just ci` as a flat list and trust CI.* Rejected: BT-6047 lists ten recipes CI calls that `just ci` never reaches, so a green local run does not predict a green CI run.

### 9. Budget

**Target.** For a pull request that touches code, on Linux:

| | Today (median of 20) | After step A | After step B: **the target** | With the optional cuts |
|---|---|---|---|---|
| Wall-clock, median | 23.1 min | about 12.5 | **14 min** | 13 min |
| Wall-clock, 90th percentile | about 28 min | | 19 min | 17 min |
| Runner-minutes, median | 86.9 | about 97 | **78** | 67 |

- **Step A** and **step B** are the two steps of decision 1, with decisions 3 and 5. Neither changes what a pull request checks.
- **The optional cuts** are not decided here: `test-install` off the pull request, which is BT-6049's to decide (9.9 runner-minutes), and the timeout-path work of decision 4 (about 2).
- The targets sit a little above the estimates below, on purpose. The estimates are sums of medians from one sample.
- A push to `main` should cost no more than a pull request with every path gate true, plus the corpus tier: about **120 runner-minutes**, against 166 today. That includes decision 2 (one OTP on `main`) and the corpus tier staying on `main`.
- The merge queue, once on, adds a run per merge. Decision 10 gives its cost.

**Where the numbers come from.** Estimates built from the measured parts (Evidence 1.2 and 1.3). They are not measurements.

| Job | Today | Step A | Step B | How |
|---|---|---|---|---|
| `build` | none | none | 6.5 | 4.8 build and test compile, doctests, about 1.5 to pack and upload |
| Rust shards | 22.4 | 3 × 10.2 + 2.2 (estimate); 38.0 measured in one run with 4 shards (11.3, 11.1, 8.0, 7.6) | 3 × 6 + 0.5 (the three-shard estimate; to be restated for four from the ten-run measurement) | 14.3 of tests in three (estimate); each shard builds (A) or downloads (B); the hermetic check recompiles (A) or does not (B) |
| EUnit | 16.0 | 10.5 | 7 | node groups, 4 to 6 min of tests (measured 2026-12-22 and 23, nightly shadow runs: 2.6 to 5.7); full build (A) or download and test-profile compile (B) |
| `test-beam` | 9.5 | 9.5 | 6 | no build in B |
| Integration, two jobs | 14.6 (median of 13 PR runs: 14.4) | 2 × 9.5 (estimate); measured, split as in decision 8 (a: REPL protocol, learning guide; b: MCP, workspace integration, parity): a 7.8 to 11.9 min (median 9.2, 11 samples), b 9.6 to 12.6 min (median 10.3, 9 samples), about 19.5 runner-minutes for the pair. Samples are job reruns on the final grouping, so queue wait is excluded; b runs just over the 10 minute target, and about 5 min of each job is the build, which step B removes. The first draft's split (a: REPL protocol, MCP; b: the rest) measured 13.1 and 9.7 | 2 × 6.5 | split so neither is the longest job; each builds in A (about 5 min of each job is the build) |
| `lint` | 6.1 | 6.1 | 6.1 | unchanged |
| `test-install` | 9.9 | 9.9 | 9.9 | unchanged |
| Path-gated jobs, weighted by how often they run | 6.9 | 6.9 | 5.4 | `check-release-build`, `test-cluster`, `test-dialyzer`, `test-desktop`, `core-diff-modes` |
| `otp-matrix`, `changes`, `docs-checks`, `ci-ok` | 2.4 | 2.4 | 2.4 | unchanged |
| **Runner-minutes** | **86.9** | **about 97** (three-shard estimate) | **about 75** (three-shard estimate) | |
| **Wall-clock** | **23.1** | **about 12.5** | **about 13.5** | A: the longest shard. B: the build, then the longest consumer |

The per-job column for today adds up to the measured median only roughly; job medians do not sum to a run median.

**A limit of the baseline.** The pull-request figures (23.1 minutes, 86.9 runner-minutes) may include runs where the `changes` job compared against a base commit that lagged `main`. Such a run starts jobs that the pull request's own diff does not call for, so it costs more than it should. The baseline is measured again once that bug is fixed (BT-6070), and the targets are corrected from it.

After each step, the implementation issue measures ten runs and corrects this table and the targets. The 90th percentile is the least certain number here: wall-clock becomes the slowest of about ten parallel jobs, and the nextest run alone varied from 11.9 to 18.7 minutes between runs of similar commits.

**Step B, measured (BT-6090).** The first pull-request run of the build-once layout (run 49163795273 on #6414) against the 20 newest successful first-attempt pull-request runs of the step A layout that touched code (`just ci-budget`'s sample). **One run is not ten:** the ten-run measurement the issue asks for is not done; it continues from `just ci-budget` (the daily `ci-budget.yml` report) as runs of the new layout accumulate, and this table is to be corrected from it.

| | Step A (median of 20) | Step B (one run) |
|---|---|---|
| Wall-clock | 24.8 min (p90 31.2) | 24.3 min |
| Runner-minutes | 119.0 (p90 132.8) | **92.1** |
| The same, leaving out the two path-gated jobs that ran in that run because the PR touched the Justfile (`core-diff-modes` 15.9, `test-runtime-order` 12.8) | about 90 | 63.4 |

Per job, minutes (step A median, then step B): `build` none, 6.5; `test-rust` legs 8.9 to 12.4, 2.7 to 6.3; `test-runtime` 15.1, 11.2; `test-beam` 9.3, 4.3; `test-integration-a` 9.8, 5.0; `test-integration-b` 10.8, 2.4; `lint` 7.1, 6.3.

- **Runner-minutes fell** by about 27 (23%) in this run, and by about 27 on the like-for-like comparison. The 78 target is not met by this run (92.1), but the run carried the two gated jobs above; the step A baseline of 119 is itself well above the ADR's 86.9 (more jobs per run since the baseline was taken). Not enough runs yet to correct the target; no revert is proposed.
- **Wall-clock did not move** (24.3 against 24.8, inside the spread of runs). As the proof step said, step B pays off in wall-clock only after phase 2: the longest consumer is still EUnit, `test-runtime` at 11.2 minutes, behind a 6.5 minute `build`.
- **Artifacts:** 430 MB per run (`build-rust-tests` 351 MB, `build-bins` 70 MB, `build-beam` 8.6 MB). At about 20 merges a day and 2.7 pull-request runs per merge, that is 54 pull-request runs plus 20 runs on `main` (each merge builds again): about 74 runs, so about 32 GB (23 GB from pull requests alone) uploaded a day, and with 2-day retention about 64 GB held at any time. The repository is public, so this is not billed; it is the figure to watch if that changes.
- The per-job budgets and timeouts of `scripts/ci/ci-budget.toml` were re-set from this one run, at 1.5 times its slowest leg rather than the 1.25 times a p90 the other budgets use, and are provisional.

**The check that holds it.**

1. **A scheduled budget check.** Once a day the `ci-budget.yml` workflow (its own workflow, not a Nightly job, so a red Nightly means the build or tests broke) reads the last 20 successful pull-request runs from the GitHub API, the same way Evidence 1 was produced. It prints the table to the job summary. It fails when the median wall-clock or the median runner-minutes is more than 10% over target. A failure is triaged by `ci-triage.yml`, which lists `CI Budget` among the workflows it watches.
2. **Job timeouts at twice the job's budget.** Today the test jobs have timeouts of 20 to 45 minutes against run times of 10 to 22. A job that doubles fails by name instead of drifting. The `build` job is the exception: a change to `Cargo.toml` misses the Rust cache and builds cold, so its timeout stays generous.
3. **The framework timeouts of decision 4.**

The script lives in the tool BT-6054 creates, next to `ci_ok`. The targets are two numbers in one checked-in file, changed by pull request.

```
$ just ci-budget
PR runs: 20 (2026-12-20 .. 2026-12-21)
                     median   target   status
wall-clock (min)       15.6     14.0   OVER (+11%)
runner-minutes         73.2     78.0   ok
slowest job: test-rust (2/3)  9.8 min  (budget 6.0)
error: PR wall-clock median is 11% over target. Slowest tests: see the job summary of run 49912345678.
```

The budget check is report-only. It files an issue through `ci-triage.yml` and is not a required check; a timing check that blocks merges would block them on runner weather. The job timeouts at twice the job's budget do change what fails a pull request.

**Alternatives.**

- *A required check on each pull request's own duration.* Rejected: one run is too noisy. Queue wait alone ranged from 0 to 12 minutes on `main`.
- *No check, review by eye.* Rejected: that is how the suite reached 23 minutes.

### 10. The merge queue and the corpus tier

**Decision.** The merge queue is turned on after the repositories move to the `beamtalk-lang` organization ("the organization move", BT-6069). Until then there is no queue.

**Two states, stated plainly.**

| | Until the organization move | After the queue is on |
|---|---|---|
| Merge queue | None. `ci.yml`'s `merge_group` trigger, its `test-corpus` job, `claude-review-queue.yml` and `scripts/ci/test_merge_queue.py` are **dormant**: kept, tested, never run | Each merge is tested as a queue entry: the pull request on top of `main` and of every entry ahead of it |
| Corpus tier | `corpus.yml` on every push to `main`, and on a pull request with the `ci:corpus` label | In the queue, behind `corpus-gate.sh`, as BT-5915 designed: once per merge, not once per pull-request run. The label stays for an early run |
| Two green pull requests that break `main` together | Found on `main` | Found in the queue, before merge |
| The docs | Say a queue runs. That is wrong today | Correct |

The dormant pieces are not removed. BT-5915 built and tested them for exactly this, and `test_merge_queue.py` keeps them from rotting.

**Why the corpus tier waits for the queue, and does not go on pull requests now.** The gate matches about 70% of pull requests (the figure in `testing-strategy.md`; not re-measured). On pull requests it would add about 25 runner-minutes per run, and with about 2.7 pull-request runs per merge, about 68 per merge. In the queue it runs once per merge: about 25. In three months the tier failed on `main` in 6 of 1,310 runs, on four separate days, and the label already gives an early run (336 labelled runs last month, 7 caught a failure). So until the queue is on, the tier stays where it is.

**What a queue run costs.** A queue run is the pull-request suite with every path gate true, plus the corpus tier when its gate matches. Estimates, from the same measured parts as decision 9, after step B:

| Per queue run | Runner-minutes | Wall-clock |
|---|---|---|
| The suite, every path gate true | about 82 | about 13.5 min |
| The corpus tier, when the gate matches (about 70% of merges) | 36 today; about 28 from the archive | Shard 1 takes 20 min today. That would make it the longest job, so the tier goes from two shards to four when the queue is turned on: about 10 min each |
| **A queue run, on average** | **about 100 to 105** | **about 14 min** |

A queue run tests a batch. `testing-strategy.md` proposes two to four pull requests per run. So the cost per merge is the figure above divided by the batch size, and each merge waits about 14 minutes in the queue after its own pull-request run is green.

**What a merge costs in all**, in runner-minutes, after step B:

| | Pull-request runs (about 2.7 per merge at 78) | Queue run | Push to `main` | Total |
|---|---|---|---|---|
| No queue | about 210 | none | about 120 | about 330 |
| Queue on, `main` run kept as it is | about 210 | about 100, less with batches | about 120 | about 430 |
| Queue on, and the suite not repeated on `main` (the first open question below) | about 210 | about 100, less with batches | about 0 | about 310 |

**Two open questions follow from the queue.** Each would change what a green pull request or a green `main` means, so neither is decided here. They are listed with the others under [Open questions](#open-questions).

1. **Should the suite run again on the push to `main`?** With a queue, the commit that lands on `main` is the commit the queue tested. Running `ci.yml` and `corpus.yml` on it again is the same work twice, about 120 runner-minutes per merge. The alternative: on a push to `main` that came through the queue, run only what the queue did not (the edge build and anything `main`-only). Against it: `main`'s own run is today the backstop for everything, and `ci-triage.yml` watches it. A direct push, or a queue that is switched off, must still get the full run.
2. **Should "before merge, but not on every push" checks move from the pull request to the queue?** The queue is the first place that runs once per merge and still before merge. `test-install` (9.9 runner-minutes on every pull-request run) and `test-cluster` are the candidates. That would give the "optional cuts" column of the target without finding a broken install after merge. Against it: a pull request can then be green and still fail in the queue, and the author finds out later. BT-6049 covers these two jobs, so this is input to it.

The full OTP window could move to the queue the same way. Decision 2 runs it nightly.

### What these decisions change about a green run

Most of this ADR changes how fast a run is, not what it checks. These parts change a required check, or what a green pull request or a green `main` means.

| Decision | What changes | What it costs |
|---|---|---|
| 2. The OTP window runs nightly, not on every push to `main` | A green `main` has passed one OTP version. Pull requests that touch the OTP window files run the window | Loses a second scheduling run per merge, which found three real races. A version-specific break is found the next day. An edge build has passed one OTP only |
| 4. Framework timeouts (120 s in nextest, a new per-test timeout in BUnit) | A test that runs past the timeout fails the pull request | A slow but correct test can block a merge |
| 6. A check moves from an in-repo test to UAT only case by case, under BT-6049 | UAT blocks promotion, not merge | Each move takes a failure from before merge to after |
| 9. Test jobs get timeouts of twice their budget, except the build job | A job that doubles in length fails | A slow runner can fail a healthy run |
| 9. The budget check is report-only | Nothing is blocked. An issue is filed through `ci-triage.yml` | It can be ignored |
| 9. `test-install` and `test-cluster` on the pull request are left to BT-6049 | Nothing here | The "optional cuts" column of the target stays open |
| 10. The merge queue is on after the organization move | A merge must also pass the queue. Until then the queue machinery stays, dormant, and the docs say it is off | Until the move, two green pull requests can break `main` together. After it, each merge waits for one more run |

The list of jobs `ci-ok` needs grows with the shards and, after step B, the build job. Branch protection does not change, because `ci-ok` is the only CI check it names.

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

**A contributor, or an agent session, with an open pull request.** Feedback in 13 to 14 minutes instead of 23. A failed shard names its tests. A slow test shows in the job summary before it becomes a habit. One new thing to learn: a test that runs past the framework timeout fails as a timeout. One new annoyance after step B: re-running a failed job more than three days later fails at the download, and the whole run must be re-run.

**Someone writing a new test.** One table says where it goes and what it may cost. BUnit is the default. A test of a timeout passes a short timeout in. A wait uses `beamtalk_test_wait`.

**Someone running tests locally.** `just ci` means what CI means. `just test-runtime` gets faster without a new command. Recipes keep their names; each gains a run-only form.

**The maintainer.** Fewer runner-minutes per pull request and per merge. A daily number that says whether the suite is drifting. Fewer red-`main` issues from the second OTP leg, and a day's delay on a kind of failure that has not happened in three months.

**Someone using an edge build on the older OTP.** The build has not been tested there. Before this ADR it had.

**Someone on Windows or macOS.** No change to what runs. A platform with several jobs builds once.

## Steelman Analysis

### Keep one build per job

- **Contributor:** "Each job stands alone. I can re-run one failed job at any time, and a broken artifact upload cannot fail ten jobs at once."
- **Maintainer:** "It is the simplest graph and the fastest wall-clock. Four building Rust shards finish in about 12 to 13 minutes (three were measured at 13 to 15). A build job is a single point of failure in front of everything, and it needs run-only recipes, three artifacts and special handling for doctests and the integration suites."
- **Answer.** This argument is why the design does it first (decision 1, step A). Step B is then a separate choice: about 20 runner-minutes saved on every pull request, and a shard added later costs a minute instead of five, against the machinery listed. The proof step decides with numbers.

### Keep the full OTP window on every merge

- **BEAM developer:** "A support window is a promise. If OTP 28 breaks, I want to know which merge did it, not which of twenty."
- **Maintainer:** "The second leg found three real races. It is the cheapest stress test we have."
- **Answer.** The second leg caught zero version-specific failures in three months. The second argument is real: it is the cost this decision accepts. A nightly failure across 20 merges is bisected by re-running the leg on a few commits.

### One CI job per EUnit shard

- **Contributor:** "Separate runners cannot collide on ports or files. Node groups on one machine can."
- **Answer.** True, and it is the fallback if the one-runner form proves flaky. It costs a setup and a download per shard. The nightly `alone` run already puts four nodes on one runner.

### No time limits, only reports

- **Someone writing a test:** "A slow test is still a correct test. Failing my pull request for speed is a new way to be blocked by something unrelated to my change."
- **Answer.** This is why budgets are reports only. What fails is one generous timeout per framework, and what it catches is a hang, which today costs the whole job's timeout to discover.

### Finer selection

- **Maintainer:** "Most pull requests touch one area. Running everything for each of them is the waste."
- **Answer.** After sharding, wall-clock no longer depends on it. The saving is a few runner-minutes on about a third of pull requests, and the cost of a wrong gate is a red `main`.

### Tension points

- Wall-clock and runner-minutes pull apart. Building in every shard is the fastest wall-clock and the most runner-minutes. Building once is slower by about a minute and about 20 runner-minutes cheaper. This ADR does the first, then the second, with a proof step between them at which the design can stop.
- "`main` is the safety net" and "`main` costs 166 runner-minutes a merge" cannot both be left alone.
- A strict budget and a noisy runner fleet do not mix. The budget check reports; the timeouts are loose.

## Alternatives Considered

Each decision above lists its own alternatives. Three were about the whole design.

### Leave it as it is

The suite is green and a pull request gets an answer in 23 minutes. Rejected: BT-6046's other issues and this one exist because the cost is felt daily. About 20 merges a day at 166 runner-minutes each, and every agent session waits out the longest job on each push. The suite also grows: BUnit is the fastest-growing layer and each new file adds compile time to `test-beam`.

### Buy larger runners

Run the same jobs on 8 or 16 cores. Rejected as the first move: the Rust run would speed up, but EUnit's time is waiting and `rebar3` start, and the duplicated builds would remain. It also turns a design problem into a bill.

### Move the heavy suites off the pull request

Run only lint and unit tests before merge, and everything else on `main`. Rejected: the three months of failed `main` runs show what that costs. A red `main` blocks everyone and takes a person to triage.

### Do the small fixes one at a time, without a design

Each of the nine decisions could be an issue of its own. Rejected: they interact. Sharding without build-once multiplies builds, which is why the two are costed together and sequenced. EUnit groups without BT-6052 multiply flakes. A budget without a baseline is a guess.

## Consequences

### Positive

- A pull request's wall-clock falls from about 23 minutes to 13 or 14, with no change to what it checks. After step B its runner-minutes fall from 87 to about 75.
- After step B, adding a shard costs a minute, so the suite can grow without the longest job growing.
- EUnit runs the way BUnit already does, and a second test order before merge becomes cheap.
- A pull request tests the combination that ships: `.beam` files built on the oldest supported OTP, run on the newest.
- There is one table for what CI runs and one for what each layer is for.
- Test time has a number, a target and a check.

### Negative

- Step A raises runner-minutes by about 10 until step B lands.
- After step B the `build` job is a single point of failure in front of every test job. A flaky upload or download fails the run. When `build` fails, every consumer is skipped and `ci_ok.py` lists each one, so the verdict is red and noisy.
- After step B every test job waits for the build. A job that today starts at once starts about six minutes later. `test-rust` can no longer run when `changes` fails, as it deliberately does today, unless `build` takes over that rule.
- Artifacts expire. "Re-run failed jobs" after the retention period fails at the download. About 650 MB per run is held for three days, which counts against artifact storage on a private repository.
- More jobs per run. Billed minutes round each job up, a burst of pull requests waits longer for runners, and the 90th percentile of wall-clock is the slowest of more jobs.
- Every test recipe needs a run-only form. That is a wide, mechanical change to the Justfile.
- Three callers keep the one-node EUnit run (Windows, coverage, the paths subset), so two ways to run EUnit remain.
- A pull request no longer compiles the runtime and the stdlib with the newest OTP. The nightly window run does.
- A version-specific break is found the next morning, not on the merge, and someone bisects it by hand. An edge build has passed one OTP version only.
- Until the merge queue is on, two pull requests that are each green can still break `main` together, and the corpus tier is checked before merge only with the label. Both are as today.
- Once the queue is on, each merge waits about 14 more minutes and costs about 100 more runner-minutes per queue run, unless the push-to-`main` run is cut back.

### Neutral

- `ci-ok` stays the one required CI check. Its `needs` list changes as jobs are added.
- The corpus tier, the opt-in labels and the path gates keep their meaning.
- `test-install`, `test-cluster` and the `cli_release` tests are untouched here. BT-6049 decides them.
- Layer-pair overlap rules wait for BT-6068.

## Implementation

High-level order.

| Phase | Work | Size | Depends on | Changes what a pull request checks |
|---|---|---|---|---|
| 1 | **Step A.** Rust in three building `slice:` shards; split the 182 s test; integration in two jobs; one run with `--test-threads 8` to settle the shard count. Measure ten runs | M | | No |
| 2 | EUnit node groups: the mode in `eunit-isolation.escript`, reading the one generated module set; shadow runs; then `just test-runtime` | M | BT-6052; the gate in decision 3 | No |
| 3 | **Proof step for step B.** In a scratch workflow on a branch: build, pack, upload; then, with no cargo or rebar3 build, run one Rust partition, BUnit, EUnit and one integration suite from the download. Check the points listed in decision 1. Record upload and download time and the runner-minutes saved | S | Phase 1 | No |
| 4 | The shard table and run-only recipes | L | BT-6047, BT-6048, phase 3 | No |
| 5 | **Step B.** `build` job and artifacts; every consumer downloads; build-tied checks and doctests move to `build`. Measure ten runs | M | Phase 4 | No |
| 6 | Framework timeouts: nextest on Linux, the EUnit `{timeout}` allowlist, a BUnit per-test timeout. Slowest-test summaries for EUnit and BUnit | M | | Yes |
| 7 | Timeout-path tests take a short timeout; remaining sleeps reviewed | M | | No |
| 8 | Budget check and tighter job timeouts | S | BT-6054; phase 1 or 5 measured | Timeouts: yes |
| 9 | OTP window to nightly; the release rule; `edge.yml`'s comment and the edge channel's description say what an edge build has passed | S | | Changes `main`, not the pull request |
| 10 | **Say the queue is not active yet.** In `testing-strategy.md` § Merge queue and § Opt-in CI checks, and in `AGENTS.md` § Opt-in CI labels: the queue is off until the organization move (BT-6069); until then the corpus tier runs on a push to `main` and with the `ci:corpus` label. Mark the `merge_group` trigger, the queue-only `test-corpus` job, `claude-review-queue.yml` and `test_merge_queue.py` as dormant in their own comments. Nothing is deleted | S | | No |
| 11 | **Turn on the merge queue.** Enable it for `main` with `ci-ok` and `Claude BeamTalk Review` as its checks; corpus tier to four shards; record the first ten queue runs (wall-clock, runner-minutes, batch size) and correct the table in this ADR; make the docs of phase 10 say the queue is on | M | The organization move (BT-6069) | Yes: a merge must also pass the queue |
| 12 | Update `docs/development/testing-strategy.md` and `AGENTS.md` § CI Commands for each phase. Its test-order isolation section has also drifted: `random` is blocking in `nightly.yml` | S | Each phase | No |

Phase 3 exists because step B rests on one assumption: that the test jobs can run from a downloaded tree. If the proof step finds they cannot, or that the saving is small, the design stops at step A and phases 4 and 5 are dropped. **Phase 3 is done (BT-6085): the assumption holds, with the changes listed in [Proof step result](#proof-step-result-bt-6085); phases 4 and 5 go ahead.**

Phases 1 and 2 do not depend on each other. Phase 2 can land first.

Tests of the CI machinery that each phase must keep green or extend: `scripts/ci/test_ci_ok.py` (every job is a `needs` of `ci-ok` and is gated), `scripts/ci/test_merge_queue.py`, `scripts/ci/test_ci_platforms.py` (the shard set), `just check-rust-platform-partition` (shards cover every test once), `just test-workflow-paths` and `just test-cache-keys`.

Affected: `.github/workflows/ci.yml`, `ci-platforms.yml`, `nightly.yml`, `corpus.yml`; `.github/actions/setup-beamtalk`; `Justfile`; `.config/nextest.toml`; `scripts/ci/ci_ok.py` and its tests; `scripts/ci/eunit-isolation.escript`; `runtime/rebar.config.script`; `runtime/apps/beamtalk_stdlib/src/beamtalk_test_case.erl` (per-test timeout); `docs/development/testing-strategy.md`.

**Single sources this design routes through, not around.** The shard table (new, one file, read by CI and by `just ci`). The path-gate list in the `changes` job. `ci_ok.py` for required jobs. The EUnit module set generated by `rebar.config.script` (today the isolation script has its own copy of the discovery pattern; phase 2 removes it). The EUnit node runner in `eunit-isolation.escript`. `beamtalk_test_wait`. `nextest_slowest.py`. ADR 0125's min-major rule for what a build is built on. No rule here is written twice; where CI and the Justfile both need one, they read the table.

### Open questions

Settled by measurement:

1. **Is the Rust run limited by CPU?** One run with `--test-threads 8` (phase 1) settles the shard count.
2. **How fast is EUnit in node groups on a CI runner?** One local run of the per-module form took 238 seconds against 681. The node-group form has not been run, and nothing was run on a CI runner. The shadow runs (phase 2) give the number.
3. **Can every suite run from a downloaded tree, and what does that save?** *Answered by the proof step (BT-6085): yes, with five changes; it saves about 40 to 43 runner-minutes on the five job families. See [Proof step result](#proof-step-result-bt-6085).*
4. **How long do upload and download of about 650 MB take on a runner?** *Answered: about 19 s to upload all three artifacts and 2 to 5 s to download each. See the table below.*
5. **Does a re-run of all jobs need `overwrite: true` on the uploads?** *Answered: no.*
6. **Can the corpus tier use the archive?** *Answered: yes, from `rust-tests` plus `beam`; `corpus.yml` still needs its own build job.*

Not decided by this ADR, because each changes what "green" means (see decision 10):

7. **Once the queue is on, should the suite still run again on the push to `main`?** Not repeating it saves about 120 runner-minutes per merge. A green `main` would then rest on the queue run, not on a run of its own.
8. **Once the queue is on, should `test-install` and `test-cluster` move from the pull request to the queue?** It saves 10 to 16 runner-minutes per pull-request run. A green pull request would no longer say the install works; the queue would. Input to BT-6049.
9. **Once the queue is on, should the full OTP window run there instead of nightly?** About 17 runner-minutes per queue run after step B.

Outside the scope of this ADR:

10. **Does BUnit's compile time (224 of 245 seconds) deserve its own issue?** It is the largest part of `test-beam`.

### Proof step result (BT-6085)

**Verdict: go ahead with step B, with the changes listed below.** The assumption holds: every suite ran from a downloaded tree with no `cargo build` and no compile of `rebar3`'s default profile. The scratch workflow was `.github/workflows/scratch-build-once-proof.yml` on branch `claude/bt-6085-build-once-proof`, not merged. Runs: [1](https://github.com/jamesc/beamtalk/actions/runs/49069719675) (first try; found the gaps below), [3](https://github.com/jamesc/beamtalk/actions/runs/49071287026) (all numbers below unless noted), and the [overwrite probe](https://github.com/jamesc/beamtalk/actions/runs/49071292192). A `cargo` shim on `PATH` failed any job that called cargo, so "no cargo" is enforced, not assumed.

**Checks, as the issue lists them.**

| Check | Answer |
|---|---|
| nextest runs from the archive on a different runner, workspace remapped | **Yes.** `cargo nextest run --archive-file … --extract-to . --extract-overwrite --workspace-remap .`, `slice:1/4` of the fast tier: 3,551 tests, all passed, 271 s of tests (run 3, `rust (same)`). It needs `bins` and `beam` unpacked first: the 70 failures of run 1 were all the missing `beamtalk-compiler-port` and stdlib `ebin` |
| BUnit uses the `bins` binary, built without test features | **Yes.** Leak check with `nm` for the BT-4749 symbols (`fault::registry`, `dropped_assignment_probe`): the archive's `beamtalk` and the `beamtalk-compiler-port` that `just build` leaves **both carry 4 test symbols**; the `cargo build --bins` binaries carry 0. The BUnit job ran `beamtalk` `868d92b8…` (0 symbols): 10,890 of 10,890 tests passed. **`bins` must stay separate from `rust-tests`.** It ran on OTP 28 and 29, with a `beam` built on 28 |
| Integration suites by running the archived test binary directly | **Yes.** `cargo nextest list --archive-file … --message-format json` gives each suite's `binary-path` and `cwd`; the binary runs there with the same libtest flags. REPL protocol, MCP, workspace integration and parity all passed. **Gap:** `cargo test -p <pkg>` also runs that package's doctests; running a binary directly does not, so the build job's `cargo test --doc` must cover every package, not only the Rust shards' |
| EUnit from the downloaded `runtime/_build` | **Yes, on OTP 29 over a build made on 28**: 12,103 and 2,307 tests, 0 failures. **A test-profile compile is still needed:** `rebar3 as test compile` took 33 s (it compiles the deps and 5 apps into `_build/test`). One more thing needs a change: `rebar3 eunit` runs a pre-hook (`compile_fixtures.escript`) that calls `cargo build --bin beamtalk`, which in a downloaded tree is a full cold build. The proof let that one call through a shim; the run-only recipe needs a way to skip it when the binary is already there |
| Symlinks and file modes survive the tar round trip | **Yes.** `beam.tar` held 15 symlinks; `rebar3 as test compile` and the EUnit run passed over the unpacked tree. The five binaries came back `-rwxr-xr-x` |
| Absolute paths baked into the build | **They break a run at another workspace path; they do not break a run on another runner.** At the same path (`/home/runner/work/beamtalk/beamtalk`, which every GitHub-hosted runner uses) nothing failed. With the tree copied to another path, 37 of 3,551 tests failed: `env!("CARGO_BIN_EXE_…")` and `env!("CARGO_MANIFEST_DIR")` are baked into the test binaries, and nextest's remap changes only the runtime environment. Step B must keep the same path, and the consumer should fail early if `$PWD` differs from the path the build job recorded |

**Timings** (run 3 unless noted; `ubuntu-latest`, 4 cores).

| Artifact | Size | Pack | Upload | Download |
|---|---|---|---|---|
| `rust-tests` | 349 MB | 42 s (`cargo nextest archive`, of which 3.3 s is archiving and the rest a re-link with test features) | 6 s, `compression-level: 0` | 3 to 4 s (15 s once, run 1) |
| `bins` | 261 MB tar, 68 MB uploaded | under 1 s, after a 22 s `cargo build --bins` | 8 s | 2 to 4 s |
| `bins` as `.tar.zst`, no recompression | 64 MB | about 1 s | 3 s | 3 s, unpack 0.2 s |
| `beam` | 19 MB tar, 8.6 MB uploaded | under 1 s | 2 s | 2 to 3 s |

Unpacking takes 3 s for the nextest archive and under 1 s for each tar. So the transfer is about 20 s on the build job and about 10 s on a consumer, well under the two minutes the ADR estimated. Pre-compressing `bins` with zstd saves 5 s of upload and nothing more; not worth a change.

**Runner-minutes saved per job.** Step A is the `main` run [49064992676](https://github.com/jamesc/beamtalk/actions/runs/49064992676). Step B is the proof job's total, with the consumer's toolchain setup and downloads included.

| Job | Step A | Step B, measured | Saved |
|---|---|---|---|
| `test-rust (1)` | 16.8 min | 5.0 min (tests only; the hermetic-home check and the doctests were not run from the archive) | 11.8 |
| `test-rust (2)`, `(3)`, `(4)` | 8.1, 6.8, 6.7 | not run; about 4.7, 3.3, 3.0 from the nextest times of BT-6076 plus 0.5 of overhead | about 10 together |
| `test-runtime` | 16.4 | 10.1 (33 s test-profile compile, 551 s of tests) | 6.3 |
| `test-beam` | 10.0 | 4.0 for stdlib and BUnit (OTP 29); metamorphic, examples and `build-examples` not run | about 5 |
| `test-integration-a` | 11.3 | 4.4; the learning guide step was not run | 6.9 |
| `test-integration-b` | 12.1 | 2.2 | 9.9 |
| **The five families** | **88.2** | **about 38, plus 7 to 10 for the build job: about 45 to 48** | **50 before the build job; about 40 to 43 after it** |

The step A `Build` step was 322 to 325 s in the integration jobs of that run; that is what each consumer no longer pays.

**The build job.** The proof's `just build` took 524 s because its rust-cache found nothing (`No cache found`; the branch did not save one), so it is a cold-build figure. With the warm cache of `main`, the build step is the 325 s above, and the job is about **7.3 minutes**: 0.5 setup, 5.4 `just build`, 0.7 `nextest archive`, 0.4 `cargo build --bins`, 0.3 uploads. The checks the ADR moves into it (doctests, `verify-generated-builtins`, `check-cli-reference`) were not run in the proof; allow 2 to 3 minutes more, so 7 to 10 in all.

**Wall-clock estimate for step B.** Build job 7.3 minutes (up to 10 with the moved checks), then the longest consumer. Today that is EUnit at 10.1 minutes, so **about 17.4 minutes: no better than step A's longest job, `test-rust (1)` at 16.8**. With EUnit in node groups (decision 3, 4 to 6 minutes of tests) the longest consumer is about 7 minutes and the total about **14.3 minutes**, in line with the 13.5 estimated above. So step B pays off in wall-clock only after phase 2; it pays off in runner-minutes at once.

**Changes the verdict requires of phases 4 and 5.**

1. Every test consumer unpacks `bins` and `beam`, the Rust shards and integration jobs included (the artifact table above is corrected).
2. The `rebar3 eunit` pre-hook `compile_fixtures.escript` must not call cargo when the binary is already built. The run-only EUnit recipe sets a switch it reads; it is a change to a runtime test fixture script.
3. Same workspace path, checked: the build job records `$PWD` and each consumer fails if its own differs.
4. The build job runs the doctests of every package whose integration suite runs as a bare test binary.
5. Land phase 2 (EUnit node groups) before or with phase 5, or step B makes the longest job longer.

**Not measured.** The hermetic-home check from the archive (it needs `cargo test`-style `HOME` handling around a nextest run); the three Rust shards 2 to 4; `test-metamorphic`, `test-examples`, `build-examples`; `test-learn`; the doctests and `verify-generated-builtins` in the build job. The 10-run measurement of phase 5 covers them.

**Open question 5: no.** A re-run of all jobs (attempt 2 of the probe run) uploaded an artifact of the same name with `overwrite: false` and passed; one artifact is listed for the run. A re-run of only the failed jobs does not re-run `build`, so it does not upload; it downloads, which fails once the artifacts expire (retention is 3 days). Two uploads of one name inside a single attempt would still need `overwrite: true`; step B has none.

**Open question 6: yes.** One corpus partition (`slice:1/6`, 73 tests) ran from `rust-tests` with `beam` and the `BEAMTALK_REQUIRE_*` variables: 72 passed. The one failure is a test over the 120 s nextest limit that BT-6079 added, which also fails `corpus.yml` on `main` itself (runs 49068604199 and before). It is not a build-once finding; it is fixed by #6354 (5-minute limit for the corpus filterset) and BT-6111 (split those tests). `corpus.yml` is a separate workflow, so it would need its own build job or the `build` job's artifacts through `workflow_run`; until the merge queue is on, leave it building for itself.

## Implementation Tracking

**Epic:** BT-6071
**Issues:** BT-6076 (phase 1: Rust shards), BT-6077 (phase 1: integration in two jobs), BT-6078 (phase 2: EUnit node-group mode and shadow runs), BT-6084 (phase 2: switch `just test-runtime` over), BT-6085 (phase 3: proof step), BT-6086 (phase 4: the shard table), BT-6089 (phase 4: run-only recipes), BT-6090 (phase 5: build once), BT-6079 (phase 6: nextest timeout and the EUnit timeout allowlist), BT-6080 (phase 6: BUnit per-test timeout and slowest-test summaries), BT-6081 (phase 7: timeout-path tests and sleeps), BT-6087 (phase 8: budget check and job timeouts), BT-6082 (phase 9: OTP window to nightly), BT-6083 (phase 10: docs say the queue is not active yet), BT-6088 (phase 11: turn on the merge queue). Phase 12 (docs for each phase) is part of each issue. BT-6070 (the path-gate bug) is done first, so the measurements are not inflated.
**Status:** In progress (2026-12-14). Done: BT-6070, BT-6076, BT-6077, BT-6078, BT-6085, BT-6086, BT-6089, BT-6090, BT-6079, BT-6080, BT-6081, BT-6087, BT-6082, BT-6083, BT-6084 (2026-12-23). Open: BT-6088 (phase 11: turn on the merge queue, after the organization move, BT-6069).

**BT-6158 (2026-12-15): the budget check, measured.** `ci-budget` had failed on every run since it was added. Last 20 successful first-attempt pull-request runs that touched code: wall-clock median 19.4 to 20.6 min against the 14 target (up to 47% over), runner-minutes median 68.6 to 71.5 against 78 (ok). Two chains set the wall-clock: `build` (7.8 min median) then `test-runtime` (10.6; about 17.5 median, 20 p90), and `test-runtime-order` (13.2 median, 14.6 p90), which started at once and built for itself. The remaining gap to 14 is about 6.6 min. What BT-6158 did and what is left:

- The 14 minutes and 78 runner-minutes are unchanged. `ci-budget.toml` carries a dated `interim_wall_clock_minutes` (20 now; 16 when BT-6084 lands; 14, and the key removed, when the `test-runtime-order` change and the `build` follow-up are done), the check fails against it, and the report prints both and the distance to the real target.
- `test-runtime-order` took the `build` download and runs as two shards (`--shard I/N`). Before: 13.2 min median, of which about 6.7 was its own build, 1 the test-profile compile and 7 to 8 the suite. After: two legs of 5.4 and 5.2 min on the PR's own run (one run, so the budget of 10 is provisional), starting after `build` (9.0 min on that run), so the chain is about 14.4 min against about 19 for `build` then `test-runtime` (10.2) on the same run.
- `build` (7.8 min median, 9.8 p90): `Build` 4.5 (268 s), the Dialyzer spec validation 1.1, the pack 0.6, the CLI reference check 0.6, toolchain set-up 0.5, uploads 0.3. Nothing but `Build` is near two minutes.
- Remaining gap: BT-6084 (EUnit in node groups) shortens `test-runtime`, the longer chain; `build` is then the next lever, and a leg of `test-runtime-order` after it is on a chain of its own (`build` then about 6 min).
- The budgets BT-6090 and BT-6272 marked provisional were re-derived from the 20-run sample.
- 2026-12-26: reached. With `build` split into `build` and `build-rust-tests`, the median of 67 full green runs is 13.2 min (p90 15.6) and 61 runner-minutes; the interim keys are deleted.
- 2026-12-29: `ci-budget` was red again (19.6 min median of 20 runs), and the cause was the wait for runners. Over 259
  runs of 12-27 to 12-29 the jobs that set the time took 13.4 to 13.9 min each day; waiting added 1.8 min on 12-28
  and 8.5 on 12-29. The report now prints the two parts, and the check still compares the whole with the target. The
  longest chain is `build-rust-tests` (4.9) then the slowest `test-rust` shard (7.9). Taken off it: the hermetic-home
  check (57 s) moved from shard 1 to `test-integration-b`, the partition check unpacks the archive once instead of
  five times, and the compiler port's test binary is no longer built at `opt-level = 3` (53 s of a core). Nothing left the pull request.

## Migration Path

Nothing changes for users of the language. For contributors:

- Recipe names stay. `just test-runtime`, `just test-rust` and `just ci` keep working at every phase.
- Each phase lands behind `ci-ok` and records wall-clock and runner-minutes before and after in its pull request.
- The 347 raised EUnit timeouts are on the allowlist the day it lands. A Rust test over 120 seconds is split before the nextest timeout lands. No test is skipped to make a phase pass.
- Phase 2 can be reverted by pointing `just test-runtime` back at the single-node run, which the Windows and coverage recipes keep.

**2026-12-23, owner decision: `main` tests the newest merge, and the EUnit order check is nightly.**
- A push to `main` no longer gets a run of its own when merges land faster than a run takes: the running run
  finishes, and only the newest waiting one is kept (`ci.yml`, `corpus.yml`, `full-env.yml`,
  `ci-platforms.yml`, the LiveView workflows; `edge.yml` already did). This replaces BT-4209's run per merge.
  A red `main` names a range of commits; a replaced commit can be tested by a dispatch on a tag or branch.
  Estimate from the pushes of 2026-12-20 to 12-23: `ci.yml` 282 runs become about 161, `corpus.yml` 299 about
  179, `full-env.yml` 299 about 247; at 81, 31 and 25 runner-minutes a run, about 4,700 runner-minutes a day less.
- `test-runtime-order` (BT-6051, BT-6158) is gone from the pull request. The nightly's `eunit-isolation`
  already ran `reverse` on the whole suite, a superset of it, so nothing had to move. It cost a pull request that ran it 11.8 runner-minutes (median of 50
  runs). An order dependency is
  now found the next night, not before the merge.

**2026-12-24, owner decision: fewer entries in a pull request's list of checks.** Nothing left the pull request
with this change, and `ci-ok` and the review stay the only required checks.
- `ci.yml` has fewer jobs than decision 8's table: `test-dialyzer` is a step of `test-beam`, `otp-matrix` a step
  of `build`, the VS Code tests and the Windows cross-check of `beamtalk-exec` are steps of `lint`, and the four core-diff jobs are one.
- The desktop, macOS and core-diff jobs are in `ci-by-path.yml`, which `ci.yml` calls only when one of their gates is
  true. All checks a label starts are called by one workflow, `label-checks.yml`.

**2026-12-24, owner decision: what a pull request no longer runs.** Found after the merge from now on, because in three
days of runs (`check-release-build`: two weeks) none of these was the only red check of a pull request:
- `check-release-build` runs on a push to `main`.
- The LiveView e2e lane runs on a pull request that changes `editors/liveview/`; a change to `beamtalk_workspace` starts it on `main`.
- `ci:uat` no longer starts `test-install` and `test-cluster`; they run on a push to `main` and nightly.
- Ctrl-C and `Subprocess open:` on the Windows release bundle, which ran only on a pull request with `ci:all-platforms`, are a step
  of the nightly's `windows` job (now its leg `windows (dist)`), so a nightly with a broken bundle isn't published.

## References

- Related issues: BT-6067 (this ADR), BT-6069 (the organization move; turning on the merge queue depends on it), BT-6046 (epic), BT-6047, BT-6048, BT-6049, BT-6051, BT-6052, BT-6054, BT-6066, BT-6068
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
