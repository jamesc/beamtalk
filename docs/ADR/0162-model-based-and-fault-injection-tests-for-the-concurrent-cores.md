# ADR 0162: Model-Based and Fault-Injection Tests for the Runtime's Concurrent Cores

## Status
Proposed (2026-12-18)

Nothing in this ADR is implemented. The measurements in [Evidence](#evidence-a-throwaway-model-of-the-class-registry) come from a throwaway model that is not in the repository. `/plan-adr` follows acceptance.

## Context

### The problem

The Erlang runtime (`runtime/apps`) is the most concurrent part of Beamtalk and the part with the thinnest tests. A survey of `runtime/apps/*/test` on `main` at `8e555fa` (2026-12-18):

| | Count |
|---|---|
| EUnit test modules (`*_tests.erl`) | 334 (390 Erlang files under the test directories) |
| Property-based tests | 0 |
| Stateful model tests | 0 |
| Tests that explore more than one schedule | 0 |
| `exit(Pid, kill)` sites in tests, each written by hand | 206, in 73 files (`grep -rnE 'exit\([^()]*, *kill\)'`; a looser pattern gives 208) |

Every runtime test is one hand-picked sequence run under whichever schedule the machine gives it. The Rust side has `proptest` (`Cargo.toml`) and the state-threading corpus tier. The Erlang side has no property library. It has a few seeded random inputs (`beamtalk_string_tests`) and one generated scenario test, described below.

The races found in the last review round were found by accident. Three appeared because a second OTP version scheduled differently. Others were found by reading the code: `methods` and `respondsTo:` disagreeing after a runtime install (BT-6234), a send by name to a crashed class answering "no such class" (BT-6250), and an install killed part-way leaving the image and the stored source in disagreement (BT-5923, fixed by ADR 0157). Each was fixed, and each fix came with one more hand-written test of the one sequence that had been noticed.

### The two cores

Two parts of the runtime carry most of that risk. Both were redesigned this month so that one process owns each write, which makes them describable by a small model.

**The edit executor (ADR 0157).** `beamtalk_workspace_edit_executor:run/2` is the one entry point for an edit of the live image. Edits run one at a time, each in an install job (`beamtalk_workspace_install_job`) that its submitter cannot kill, with a journal (`beamtalk_workspace_install_journal`) and a roll-forward recovery rule for a job that dies. The promise is that the loaded code, the stored source and the ChangeLog agree after any sequence of saves, loads, renames, removals and interrupts.

**The class registry and class row (ADR 0158).** A class is a `beamtalk_object_class` process. Its facts are one ETS row written by one whole-row insert (decision D1), and every reader reads the row. A crashed class is restarted by `beamtalk_class_monitor`, or by the first caller that resolves it through `beamtalk_class_registry:ensure_class/1`; both go through `restart_class/1` and one restart limit (BT-6250). The promise is that every reader sees one consistent row, and that a class that exists is never reported as missing.

### What exists already

- **One hand-rolled generated test.** `beamtalk_workspace_edit_interleaving_tests` (BT-5957, 571 lines) runs eight seeds. Each seed gives four submitters a short script of saves, loads, protocol installs, a rename and `ClassBuilder` registrations, lets them race for the executor, and checks at the end that the class table, the stored source and the ChangeLog agree. It has no shrinking, no fault, no check between steps, and its own seed plumbing (`BT_CORPUS_SEEDS`, `BT_CORPUS_SEED`).
- **Reader-against-writer loops.** `beamtalk_class_row_atomic_tests` (BT-5938) runs four reader processes against one writer for 150 cycles and checks one invariant per test.
- **Kill-point tests.** `t_kill_mid_install_consistent` and `t_kill_job_mid_install_recovers` (`beamtalk_repl_loader_tests`) park an install at a named point, kill the caller or the job there, and check what is left. They are deterministic and each covers one kill point.
- **`beamtalk_test_wait`** is the one way a test waits (ADR 0159 decision 4). `beamtalk_test_class`, `beamtalk_test_proc` (with `kill_and_wait/1`), `beamtalk_test_boot` (with `with_app_env/4`), `beamtalk_test_log:quietly/1` and `beamtalk_test_module` start, stop, kill, configure, silence and build what a test needs.

### Constraints

- **ADR 0159's budgets.** A pull request targets 14 minutes and 78 runner-minutes. An EUnit test has a 1 second budget and a 5 second timeout; a raised timeout needs an allowlist entry. An EUnit module has a 10 second budget. EUnit runs as node groups, so a test must not assume it is alone in its node.
- **An EUnit test runs in more places than one.** `test-runtime` and `test-runtime-order` on a pull request, the `alone`, `reverse` and `random` isolation orders and the full OTP window nightly, and `rebar3 eunit` in one node on Windows and under cover. Whatever is added to EUnit runs in all of them.
- **The OTP window.** A pull request runs the BEAM suites on the newest OTP only; the full window (28 and 29 today, `otp-support.toml`) runs nightly. A change to `runtime/rebar.config` runs the full window on that pull request.
- **Dependencies.** `docs/development/architecture-principles.md` asks for a licence compatible with Apache-2.0 or MIT, active maintenance and a stated reason for each dependency. The runtime's only test dependency today is `meck`.
- **The per-class process stays.** ADR 0158 D3 deferred its removal. Nothing here depends on removing it or argues for it.
- **A failing test must be reproducible by the person who gets it.** A test that fails one run in fifty with no way to replay it costs more than it finds.

## Decision

The short form:

1. Stateful model tests are written with PropEr's `proper_statem`, sequential and parallel. PropEr is a test-profile dependency only.
2. Two models, in this order: the class registry, then the edit executor. Each has a stated abstract state, command set and postconditions.
3. Fault injection is a generated command inside those models, not a separate property.
4. The sequential property runs on every pull request with fixed generation. The parallel property and the large random runs are nightly.
5. A failure saves its shrunk command sequence as a file, and that file is what is replayed. A counterexample becomes a permanent example test before the fix merges.
6. A model failure is never re-run to green. It is replayed, classified as one of four things, and acted on.
7. Everything outside the two cores is out of scope, by a stated list.
8. PropEr samples long sequences against the real system; Concuerror (BT-6412) enumerates schedules of short protocols against stubs.
9. The work is staged. The first stage is the registry model; the later stages wait for what the nightly run finds.

### 1. Tool: PropEr `proper_statem`

`proper_statem` generates a list of symbolic calls from a `command/1` generator, runs them against the real system, checks a postcondition after each, and shrinks a failing list to a short one. `parallel_commands/1` generates a sequential prefix and two concurrent branches; `run_parallel_commands/2` runs the branches in separate processes and passes if some interleaving of the observed results is explained by the model (a linearizability check).

| | |
|---|---|
| Licence | GPL-3.0-or-later, no linking exception. See [Open questions](#open-questions), question 1 |
| Latest release | 1.5.0 on hex.pm, 2025-04-02 (the previous one was 2021-05-18) |
| Maintenance | Active: commits on `master` through 2026-10-27, including "Extend CI to 29.1" and OTP 29 warning fixes in May 2026. Those are after 1.5.0 |
| OTP window | The README states OTP 21.3 to 29.1. 1.5.0 was used on OTP 28 for the evidence below. It has not been run on OTP 29 here |
| Parallel state machines | `parallel_commands/1` and `run_parallel_commands/2` are documented and exported in 1.5.0 |

PropEr is added to the `test` profile of `runtime/rebar.config` with an exact version, next to `meck`. It is never in a release: the test profile is not part of the bundle.

**Properties run from EUnit, not through a plugin.** A property is called from an ordinary `_test_` function, so it runs in the node groups ADR 0159 decision 3 set up, under the same timeout rule, and is found by the same module discovery. `rebar3_proper` is not adopted: its last release is from 2020, it adds a second runner beside the node-group runner, and ADR 0159 decided against a second runner.

**One shared helper.** A new `beamtalk_test_model` module in `beamtalk_test_support` is the only place that calls PropEr. It sets the case count, pins or prints the seed, bounds shrinking, saves a counterexample and replays one. If the interleaving corpus is later replaced (stage 3), its seed plumbing moves there, so there is one seed convention and not two.

A model module includes `proper/include/proper.hrl` before `eunit/include/eunit.hrl`: both define `?LET`, and EUnit's definition is the guarded one.

```erlang
%% runtime/apps/beamtalk_runtime/test/beamtalk_class_registry_model_tests.erl (proposed)
-include_lib("proper/include/proper.hrl").
-include_lib("eunit/include/eunit.hrl").

%% Always: 100 sequential cases, pinned generation (decision 4).
sequential_test_() ->
    {setup, fun setup/0, fun teardown/1, fun() ->
        beamtalk_test_model:check(sequential, ?MODULE)
    end}.

%% Only when BT_MODEL_CASES is set (the nightly run and `just test-models-soak`).
soak_test_() ->
    beamtalk_test_model:soak(?MODULE, fun setup/0, fun teardown/1).
```

### 2. The models

A model is three things: an abstract state small enough to read, a set of generated commands, and a postcondition per command. The commands call the runtime's public functions, by name and not by pid, because a pid changes when a class restarts.

#### The class registry model

**Abstract state.** A map from class name to that class's own instance selectors, for every class that exists. The class pool is small on purpose (three names, three selectors): collisions are where the bugs are.

| Command | Runtime call | Effect on the model | Postcondition |
|---|---|---|---|
| `define(Name, Sels)` | `beamtalk_object_class:start/2`, then `update_class/2` on `already_started`, as `beamtalk_class_builder:start_or_update/2` does | the class exists with `Sels` | answers `ok` |
| `redefine(Name, Sels)` | `beamtalk_object_class:update_class/2` | `Sels` if the class exists | `ok`, or not found exactly when the model has no such class |
| `remove(Name)` | a deliberate stop of the class process | the class is gone | answers `ok` |
| `kill(Name)` | `exit(Pid, kill)`, then wait for the `'DOWN'` and nothing else | a class with a module is restarted from it and loses its runtime redefinitions; a class without a module is removed (BT-4646) | none: two killers may both find the process alive |
| `lookup(Name)` | `beamtalk_class_registry:ensure_class/1` | none | a pid exactly when the class exists |
| `methods(Name)` | `ensure_class/1`, then `beamtalk_object_class:methods/1` | none | the model's selectors |
| `responds(Name, Sel)` | `ensure_class/1`, then `beamtalk_object_class:has_method/2` | none | `Sel` is one of the model's selectors |

**The monitor is a third actor.** `beamtalk_class_monitor` restarts a killed class on its own, and it is not a command. The model treats a kill and the restart as one step. That is sound only for callers that resolve the class by name through the recovering resolver, because they either see the old process or wait for the new one. So the reader and writer commands are by-name entry points. A command that resolves a pid and then uses it is two runtime calls that the model counts as one, and finding 6 of the Evidence is what that looks like.

**The invariant** is the issue's "every reader sees one consistent row", made checkable: every answer of a reader equals what the model says at some point between the reader's call and its return. In the sequential property that is one point. In the parallel property it is PropEr's linearizability check.

**What the first implementation changes from the throwaway.** The readers become the by-name reflection entry points of `beamtalk_behaviour_intrinsics` that BT-6234 was about (`methods`, `selectors`, `includesSelector:`, `respondsTo:`, `>>`), each with the same postcondition; this is part of the first version and not an extension, for the reason above. A killed class with a real backing module comes back with that module's compiled selectors, not with none: the empty list in the code below is right only for the throwaway's stub modules. Later additions, each a command: a superclass edge (inherited selectors, `canUnderstand:`), class-side methods, rename. The restart limit is not modelled, because it depends on a time window.

**Fixture rules, because the node is shared with other test modules.** Class names are unique to the model. The restart limit is lifted with `beamtalk_test_boot:with_app_env/4` and restored. Log output from the kills is captured with `beamtalk_test_log:quietly/1`, not by changing the node's log level. The kill command is `beamtalk_test_proc:kill_and_wait/1`. Stub modules are built with `beamtalk_test_module`. Teardown removes the model's classes, forgets their restart history, and calls `beamtalk_test_wait:sync/1` on the monitor before unloading the stubs, so that no restart of a model class lands in the next module's time.

```erlang
%% The model's side of two commands (from the throwaway, unchanged).
next_state(S, _R, {call, _, redefine, [N, Sels]}) ->
    case S of
        #{N := _} -> S#{N => Sels};
        _ -> S
    end;
next_state(S, _R, {call, _, kill, [N]}) ->
    case {S, backed(N)} of
        {#{N := _}, true} -> S#{N => []};
        {#{N := _}, false} -> maps:remove(N, S);
        _ -> S
    end;

postcondition(S, {call, _, methods, [N]}, R) ->
    R =:= (case S of
        #{N := Sels} -> {ok, Sels};
        _ -> not_found
    end);
```

#### The edit executor model

The executor is modelled in two layers, because an edit that compiles costs about 100 ms (ADR 0157's gate measured a p99 of 124 to 184 ms for one edit) and the queue's rules do not need a compile to be tested.

**Layer 1: the queue.** `run/2` takes any fun, so the edit is a stub that records that it ran, in an ETS table the test owns.

- *Abstract state:* the list of edits that must have run, in order; the set that must not have run; whether an edit is in progress.
- *Commands:* `submit(Wait)` with `infinity`, `no_wait` or `{deadline, Ms}`; `submit_nested` from inside an edit; `submit_from_class_process`; `kill_submitter`; `kill_job`; `kill_executor`; `interrupt(Id)`; `queued()`.
- *Postconditions:* edits submitted as jobs never overlap; started edits run in submission order; an edit whose submitter died before it started never runs; an edit that started always finishes, whatever was killed; `no_wait` is refused exactly when something is running or queued; after any sequence the queue drains and the next edit runs at once.

Three things in the executor as it is today shape this layer, and each is settled before the model asserts on it:

- *Executor kills are rationed.* `beamtalk_workspace_sup` allows 5 restarts in 10 seconds. The fixture starts the executor and the job supervisor under a supervisor of its own with a high intensity, and the generator allows at most one `kill_executor` per case.
- *The restart gap.* While the executor restarts, `run/2` polls for up to two seconds. The model passes a short wait in, which needs the wait to be an argument or an application variable; that is the small production change ADR 0159 decision 4 already asks for in a timeout path.
- *A class process holding the slot.* The executor's own documentation says that after an executor death a new edit can overlap a class process that held the slot. "Edits never overlap" is therefore asserted for jobs only, and whether the class-process overlap is acceptable is a contract question for decision 6, not something the model decides.

**Layer 2: the image and the stored source.** Real edits through the compiler.

- *Abstract state:* for each class of a small pool, the set of selectors it should have.
- *Commands:* save a method, remove a method, load a file, install a protocol, rename a class, remove a class, register through `ClassBuilder`, and interrupt the request.
- *Job kills are enumerated, not sampled.* The journal has six markers. A table-driven test kills the job at each marker for each kind of edit and checks the invariant after recovery. That is a finite set, and sampling it would only find its members slowly.
- *The invariant* is the issue's "the image and the disk agree after every sequence", checked after every command at quiescence and not only at the end: a selector is live in the image exactly when it is in the stored source, both equal the model's set, and the ChangeLog has one entry per edit that the model says landed.

Layer 2 covers the same property as `beamtalk_workspace_edit_interleaving_tests`, with its scenario, its scripts and its five end-state checks as the model's commands and postconditions. That test runs on every pull request today. It is deleted, with its timeout allowlist line, only when layer 2 runs on the pull request too; if layer 2 is too slow for that, the corpus stays as the pull-request guard and layer 2 is its nightly form, sharing the scenario code through one module. Two generators that drift apart would be the duplication the repository's rules forbid.

Neither layer was built for this ADR. Their cost is an estimate, and [Open questions](#open-questions) question 3 says how it is settled. Layer 2 is in the last stage (decision 9).

### 3. Fault injection: a generated command, in the same model

"Kill a process at a random step" is a command the generator picks like any other, with its own weight (about one command in ten in the throwaway). It is not a separate property. The reason is in the evidence: the first real finding was a kill followed by an ordinary write, and a separate fault property would need its own copy of the model to say what a write should answer after a kill.

Two rules make the fault usable.

- **The fault is complete when the process is dead, not when the system has recovered.** The command waits for the `'DOWN'` and returns (`beamtalk_test_proc:kill_and_wait/1`). The commands that follow run inside the recovery window. Without the wait for the `'DOWN'`, the model cannot say whether a following read came before or after the kill; with a wait for recovery, the window that BT-6250 was about is never tested.
- **The model says what a kill does to the state.** For the registry: a restart from the module, or a removal. For the executor: nothing for a kill of the submitter after the edit started, a dropped edit before, and a roll-forward for a kill of the job.

Which process a kill command may target is fixed per model: the class process for the registry; the submitter, the install job and the executor for the executor model. `beamtalk_class_monitor`, `beamtalk_class_sup` and the ETS heir are not targets in the first version.

**The 206 hand-written kills.** The models make none of them redundant on the day they land. They are candidates only where the kill is of a process the model also kills:

| Test modules | Kill sites | Disposition |
|---|--:|---|
| `beamtalk_class_registry_tests`, `beamtalk_class_in_caller_tests`, `beamtalk_class_instantiation_tests`, `beamtalk_behaviour_intrinsics_tests` | 23 | candidates once the registry model has the extensions above |
| `beamtalk_workspace_edit_executor_tests`, `beamtalk_workspace_install_job_tests`, `beamtalk_repl_loader_tests` | 12 | the executor and submitter kills are candidates for layer 1; the tests that kill at a named point stay, because they are deterministic at a point the generator only reaches by chance |
| Everything else: supervisors (23), actors (11), announcements (11), IO capture, tracing, sessions, the WebSocket handler, and the rest | 171 | out of scope (decision 7); unchanged |

So at most about 35 of 206. A hand-written kill test is deleted only when two things are shown in the pull request that deletes it: the model generates its sequence (the command set covers it), and the model fails when the fix that the test guards is reverted. Otherwise it stays. The count is a ceiling, not a target.

### 4. Where it runs, and for how long

| | Pull request and push to `main` | Nightly |
|---|---|---|
| What | The **sequential** property of each model that is green (decision 9) | The sequential and the **parallel** property of every model |
| Where | Inside EUnit, as an ordinary test | The same test modules, run by `eunit-isolation.escript` with `BT_MODEL_CASES` set, as a step in `nightly.yml` beside `eunit-isolation` |
| Cases | 100 | 20,000 per property to start; set from the first ten nights |
| Generation | Fixed | Random; the seed is printed first |
| Purpose | The model still compiles, still matches the runtime's contract, and still passes the sequences it passed yesterday | Find new sequences and new schedules |
| On failure | Fails the pull request | Fails the nightly step; `ci-triage.yml` files it with the counterexample file |

**Why only the sequential property on a pull request.** A pull request should fail for what it changed. A sequential property with fixed generation is a deterministic test: the same commands, one process, the same answers. A parallel property is not, whatever the seed: its schedule is the machine's, and an EUnit test runs several times per pull request and again in every nightly order and on every OTP (see Constraints). A parallel failure on an unrelated pull request would leave its author with a red run and, under decision 6, no permitted re-run. So the parallel property never runs on a pull request. This costs the pull request nothing the evidence shows: the first finding came from the sequential property with a kill command.

**How generation is fixed.** `proper:quickcheck/2` in 1.5.0 has no seed option; its seed defaults to the clock. It does not reseed a process whose `rand` state is already set, so seeding `rand` before the call pins generation. That was checked for this ADR (two runs seeded alike generated the same 50 command lists; a different seed generated different ones), and it is undocumented. `beamtalk_test_model` owns the mechanism and has a test that two pinned runs generate the same sequences, so a PropEr release that changes it fails that test and not a model. The fallback is a checked-in file of generated command lists, run with `proper_statem:run_commands/2`.

**The budget.** The registry throwaway took 0.11 to 0.17 seconds per 100 sequential cases (see Evidence). That fits the 1 second per-test budget with no timeout allowlist entry. It was measured without cover and outside `rebar3 eunit`; the number under both is the first implementation issue's to measure, and a property that cannot run 100 sequential cases in a second on a CI runner runs fewer or runs nightly only. No budget of ADR 0159 is raised.

**Shrinking is bounded on the pull request.** A failing property that is still shrinking when EUnit's 5 second timeout fires prints nothing. On a pull request the helper writes the unshrunk failing case before shrinking starts and passes `{max_shrinks, N}` with a small N. Full shrinking happens in the nightly run or locally, from the saved case.

**The nightly run is not a second runner.** It is the model test modules, run one per fresh node by the script that already does that, with `BT_MODEL_CASES` and optionally `BT_MODEL_SEED` in the environment. Each model module carries one raised EUnit timeout for that mode, with its line in `scripts/ci/eunit-timeout-allowlist.txt`. The step is a row in `scripts/ci/ci-table.toml` and a `just test-models-soak` recipe, and has a 10 minute job timeout for all models together. At the measured rate, 20,000 parallel cases of the registry model take about a minute.

### 5. Reproducing a failure

**The unit of reproduction is the counterexample, not the seed.** A seed regenerates the same sequences only with the same case count, because PropEr's size schedule depends on it, and a re-run executes every earlier case again. For a parallel failure even the same commands run under a new schedule. So every failure is saved as a file holding the command sequence (shrunk, or unshrunk where shrinking was cut short), the seed and the case count, in `file:consult/1` form, and that file is what is replayed.

**What the failure prints.** The format is proposed; the counterexample shown is the parallel form of finding 1 from the Evidence:

```
beamtalk_class_registry_model_tests: parallel property failed after 189 of 20000 cases
  shrunk to:
    prefix:   define('PmC', [bar,baz,foo])
    branch 1: redefine('PmC', [bar,baz,foo]); kill('PmC')
    branch 2: redefine('PmC', [bar,baz])
  branch 2, redefine('PmC', [bar,baz]) answered:
    {exit,{noproc,{gen_server,call,[<0.153.0>,{update_class, ...}]}}}
  no interleaving of these answers is possible in the model
  saved: _build/test/model-failures/beamtalk_class_registry_model_tests-parallel-1.term
  replay 200 times: just test-models-replay <that file>
```

The nightly step uploads the file with the job's other artifacts. `beamtalk_test_model:replay/3` runs one saved case N times and reports how many failed. A sequential case fails every time or is not a counterexample. In the throwaway, a shrunk parallel counterexample failed 497 of 500 replays.

**From counterexample to permanent test.** Before the fix merges, the counterexample becomes an example test in the core's own `_tests` module:

- A sequential counterexample is written out as the plain calls it shrank to. Three commands in the first finding below.
- A parallel counterexample is written as a deterministic test that forces the interleaving, by parking a process at a named point the way `t_kill_mid_install_consistent` does, or with `beamtalk_test_wait:sync/1`. A replay loop is not a regression test: it passes sometimes on broken code.
- The fix's pull request shows the example test failing before the fix. This is the rule the repository already applies to a state-threading fix.

The pinned pull-request generation is not changed to make room for a fix.

### 6. Flakiness policy

A model test that fails one run in fifty is one of four things. Which one is decided by replay and by the written contract, and never by re-running the job until it is green.

1. **Replay** the saved counterexample 200 times on the commit that failed.
2. **Classify.**

| Kind | How it is told | Action |
|---|---|---|
| **Runtime bug** | The runtime's answer contradicts its own documented contract, or two of its own answers contradict each other | An issue with the counterexample and the replay rate; the example test of decision 5; the fix |
| **Contract gap** | The runtime did what its documentation says, and the model expected more (a reader that exits `noproc` for a removed class, where the doc says it does) | The model's wrapper changes, with a comment that cites the documentation |
| **Contract undecided** | The documentation does not say what the call answers in this state, or says something that reads as an oversight (`update_class/2` answering "no such class" for a class that is restarting) | An issue that asks the question. The maintainer answers it, the answer goes into the function's documentation, and the case becomes one of the two rows above. Until then the generator does not produce the sequence, with the issue linked at the line that excludes it |
| **Model bug** | The model's own state or postcondition is wrong (two killers both answering `killed`) | The model changes. No runtime change |

3. **If it does not replay** (0 of 200), the counterexample is kept on an issue labelled as a model flake, and the property keeps running. Three such issues on one property without a classification stop that property's nightly run until one is classified. That is the only quarantine, it is per property, and it needs the three issue links in the line that does it.

A wrapper may not retry a runtime call to hide a race, except where the contract says the caller is expected to retry, and then the retry is in the wrapper with the citation. The throwaway broke this rule on purpose to keep going past its first finding, and the residual failure rate it left (about one parallel case in 3,000 to 4,000) is what a hidden race looks like from outside.

There is no `flaky` annotation, no automatic retry and no allowlist of known failures.

### 7. Scope limit

Modelled: the class registry and class row, and the edit executor with its job and journal. Not modelled, and why:

| Area | Why not | What covers it |
|---|---|---|
| Actor message dispatch, mailboxes, futures, call timeouts | The state is the user's program; there is no small model of "an actor" | BUnit, and BT-6412's first Concuerror target |
| Supervisors and `Supervisor` classes | OTP's supervisor is the mechanism, and it is OTP's to test | The existing supervisor tests, with their 23 kills |
| Hot reload state migration (`beamtalk_hot_reload`, shape versions) | The result depends on user data and `code_change`; the model would be the feature | Its own tests, and ADR 0157's kill-during-reload gate test |
| REPL sessions, the WebSocket handler, request jobs (ADR 0157 Part B) | A protocol with clients; the surface is the wire | `tests/repl-protocol`, the parity tests |
| Distribution, `pg`, cluster | More than one node | `test-cluster`, UAT (ADR 0154) |
| The compiler port and `code_server` | Not Beamtalk's concurrency; both serialise their callers | Used as they are by executor layer 2 |
| `persistent_term` shadow flags and static-call maps, the derived cache | Caches of the row. A stale cache shows as a wrong reader answer in the registry model once dispatch is a reader command, which is how they are covered: through the answer, not as a model of their own | The registry model's extensions |
| The class restart limit | Time-windowed | Its own tests, with a shrunk window |

A third model is a new decision, made by amendment to this ADR with the same three things: state, commands, postconditions.

### 8. Relationship to Concuerror

BT-6412 is a spike on Concuerror for three short protocols. The two tools answer different questions.

| | PropEr state machines (this ADR) | Concuerror (BT-6412) |
|---|---|---|
| Input | Generated sequences of 1 to about 40 commands | One short test, written by hand |
| Schedules | Whatever the scheduler does, sampled many times | Every interleaving, up to a preemption bound |
| System | The real one: ETS, the code server, the class supervisor, the compiler port | A few instrumented processes; NIFs cannot be instrumented, timeouts are not timed |
| Finds | Wrong answers after unusual sequences, and races wide enough to hit by sampling | Races of any width in a small protocol, with the exact interleaving |
| Says "no bug" | Never | Yes, for that test and that bound |

**The division.** The models own the two cores end to end. Concuerror owns protocols of at most four processes that can be isolated with few stubs. BT-6412's second target, the install journal, sits inside the executor core: Concuerror checks the journal's write, kill and recover rule exhaustively, and executor layer 2 treats the journal as a part of the job and checks only that the image and the stored source agree after a job is killed at each marker.

**The hand-off.** A parallel counterexample that replays rarely (under 1 in 20) and involves at most four processes and no port is a candidate Concuerror test: PropEr found that a race exists, and Concuerror can give the interleaving. A Concuerror finding becomes an example test under decision 5, the same as a PropEr one.

Concuerror's README states OTP 20.3 to 23.3 and its last hex release is from 2020. Whether it runs on OTP 28 is BT-6412's to find out. This ADR does not depend on it.

### 9. Staging

The evidence supports the registry model. It does not yet support the rest, so the rest waits for it.

| Stage | What | Starts when |
|---|---|---|
| **1** | PropEr and `beamtalk_test_model`. The registry model: both properties nightly from the day it lands; the sequential property on the pull request once findings 1 and 5 of the Evidence are fixed or decided and the nightly run has been green for ten nights | Acceptance, and the answer to open question 1 |
| **2** | Executor layer 1, nightly; on the pull request (sequential) by the same rule | Stage 1's nightly run has produced findings and each is classified. If it has produced none in thirty nights, this ADR is revisited before more is built |
| **3** | Executor layer 2 with the enumerated job kills; the decision on the interleaving corpus; the kill-test review of decision 3; the Concuerror hand-off of decision 8 | Stage 2 is on the pull request, and BT-6412 has reported |

A model cannot merge into the pull-request run while it fails on `main`. The registry model as the throwaway had it does fail on `main`, on finding 1. So the order inside stage 1 is: the model lands nightly-only and red, the findings are fixed or decided, the model goes green, and then its sequential property joins the pull request.

## Evidence: a throwaway model of the class registry

One model was built before this ADR was written, to learn what such a model costs and finds. The class registry was chosen over the executor because a class starts from a plain map (`beamtalk_object_class:start/2`): no compiler port, no workspace, no `meck`. The model is the one in decision 2, with three class names (two with a backing module, one without) and three selectors. The code is not in the repository.

**Setup.** PropEr 1.5.0 from hex.pm, OTP 28, a 4-core Linux machine, the runtime at `8e555fa` built with `just build`. One `erl` node with the class registry tables, `beamtalk_class_sup` and `beamtalk_class_monitor` started, the restart limit lifted through `class_restart_limit`, and the logger silenced.

**Scaffolding.**

| | |
|---|---|
| Model module | 290 lines: about 70 of model (state, generator, `next_state`, postconditions), 115 of wrappers around the runtime calls, 60 of fixture, 30 of properties |
| Stubs | Two modules generated with `compile:forms/1`, each exporting `__beamtalk_meta/0` and `has_method/1`, so that a killed class is restarted and not removed. 15 lines |
| Mocks | None |
| Production changes | None |
| Changes to the model before it mostly passed | Ten, one per failure in the table below and its variants |

**Time.**

| Run | Time | Per 100 cases |
|---|--:|--:|
| Sequential, 100 cases, three runs | 0.13 to 0.17 s | 0.13 to 0.17 s |
| Sequential, 5,000 cases | 5.4 s | 0.11 s |
| Parallel, 300 cases, nine passing runs | 0.73 to 0.90 s | 0.24 to 0.30 s |
| Parallel, 5,000 cases (failed at case 3,959) | 17.9 s to the failure | 0.45 s |
| One whole `erl` run of 100 cases, with node start and fixture | 0.7 to 0.9 s | |

A failing run costs more than a passing one, because of shrinking and of calls that wait on a dying process: the first run, which failed with an exit from a dead process, took 28 seconds for 77 cases and 6 shrink steps. That was one run and was not investigated.

**What it found.** In order, each from the first failure of a run:

| # | Found after | Shrunk to | What it is |
|--:|---|---|---|
| 1 | 77 sequential cases | `define(A, _)`, `kill(A)`, `redefine(A, _)` | **Runtime finding, in part a contract question.** `beamtalk_object_class:update_class/2` resolves the class with `whereis_class/1` and then calls the pid. Three forms appeared. An exit `noproc` when the class dies between the lookup and the call, and (in the parallel run) an exit `normal` when it races a deliberate removal: the function's spec has no exit, so these are bugs. `{error, {class_not_found, A}}` for a class that exists and is restarting: the code returns it on purpose for an unregistered name, and whether a restarting class should get it is undecided (decision 6). `beamtalk_class_builder:start_or_update/2` reaches all three on the reload path, after `start/2` answered `already_started`. It is the write-side case of BT-6250, which fixed the read side |
| 2 | 95 sequential cases | `define(A, _)`, `kill(A)`, `define(A, _)` | **Model bug.** The model said a second `define` of a crashed class answers "already there". The runtime starts it fresh, which is what `start_or_update/2` relies on. The command became register-or-update |
| 3 | 23 parallel cases | `define(C, _)`, then `kill(C)` beside `kill(C)` | **Model bug.** Two killers both found the process alive. The kill's answer is not part of the contract |
| 4 | 189 parallel cases | `kill(B)` beside `define(B, _)` | **Contract gap.** `start/2` answered `{error, killed}`: the kill landed inside `init/1`. A separate probe killed a starting class 300 times; all 300 died before the row was published and left nothing behind. A kill later in `init/1`, after the row is published and before `beamtalk_class_monitor:watch/2`, was not reached and is not ruled out |
| 5 | under 300 parallel cases (count not recorded) | `define(B, _)`, then `kill(B)` beside `remove(B)`, `redefine(B, _)` | **Runtime finding, seen through the wrapper only.** A stop that loses a race with a crash exits, and the monitor restarts the class: the removal did not happen. `removeFromSystem` calls `gen_server:stop/1` bare at the same point (`beamtalk_behaviour_intrinsics.erl`, the class removal). Not reproduced through `removeFromSystem` itself |
| 6 | under 300 parallel cases (count not recorded) | `kill(B)`, `methods(B)` beside `remove(B)` | **Contract gap.** `methods/1` exits `noproc` for a pid whose class was removed. The function's documentation says so |
| 7 | between 2,700 and 3,000 parallel cases in one series of runs, and 3,959 in another | `define(B, _)`, then `define(B, _)` beside three `kill(B)` | Finding 1 again, past the two retries the wrapper had been given. This counterexample failed 497 of 500 replays |

Also one scaffolding bug (the `remove` wrapper did not expect the exit shape of a stop that was killed).

**What the numbers say.**

- Two runtime findings in a core that had two audits and two bug-fix issues in the same fortnight, from 290 lines and about a second of machine time each. Neither is severe: both need a crash at the same moment as a reload or a removal. Both are the kind the issue describes, a window nobody wrote a test for.
- Four of the seven failures were the model or the contract, not the runtime. That ratio is the real cost of a model, and it is paid mostly in the first days. It is also the product: after it, the model is a written statement of what each call answers after a crash, which the runtime did not have.
- Sequential cases with a kill command found the first bug. The parallel property was needed for findings 3 to 7.
- Shrinking worked: 27 sequential commands to 3, and a parallel case of 20 commands to 3.
- Sampling is slow at narrow races. Finding 7's sequence was generated once in about 3,000 cases, and then failed almost every replay. A 100-case run would not have found it; a nightly run of 20,000 would, most nights.

**What it did not show.**

- It did not drive `beamtalk_behaviour_intrinsics`, so it could not have found BT-6234. The extensions in decision 2 are for that.
- It was not run against the commits before the BT-6250 and BT-6234 fixes. Whether the model would have found those two bugs is not known. The implementation's first gate is that check.
- It was not run on OTP 29, on a CI runner, under cover, or inside an EUnit node group beside other modules. It changed the node's log level and left the restart limit lifted, which the fixture rules of decision 2 do not allow.
- It never pinned generation. The seeding mechanism of decision 4 was checked separately, on generation only.
- No edit executor model was built. Its cost is estimated from ADR 0157's measurements, not measured.

## Prior Art

**QuickCheck state machines and PULSE (Erlang).** The technique is Quviq QuickCheck's `eqc_statem`. Claessen and others, "Finding Race Conditions in Erlang with QuickCheck and PULSE" (ICFP 2009), added parallel command sequences checked for linearizability and a user-level scheduler, PULSE, to make schedules repeatable. Hughes and Bolinder, "Testing a Database for Race Conditions with QuickCheck" (Erlang Workshop 2011), found five races in `dets` this way, in code that had been in production for over a decade. Quviq QuickCheck is commercial and PULSE is part of it. Adopted: the method. Not adopted: the product.

**PropEr.** The open implementation of the same interface, including `parallel_commands`. It has no controlled scheduler, so a parallel failure is sampled, not replayed; decisions 5 and 6 are built around that. RabbitMQ's `ra` and `khepri` (both Apache-2.0 and MPL-2.0) carry PropEr in their test profiles. Apache CouchDB removed it over the licence. Erlang/OTP's Common Test ships `ct_property_test`, which runs a property under QuickCheck, PropEr or Triq, whichever is installed.

**Triq.** Apache-2.0, which would settle the licence question. Its last release is 1.3.0 from 2018. Not adopted: the repository's dependency rule excludes unmaintained packages, and a parallel state-machine runner could not be confirmed.

**Elixir.** `StreamData` (Apache-2.0, maintained) has generators and shrinking and no state machines. `PropCheck` wraps PropEr and inherits its licence. Neither adds anything for an Erlang test suite.

**Concuerror.** Stateless model checking of Erlang programs (BSD-2-Clause). See decision 8.

**Pharo and Squeak.** No maintained property-based or model-based testing library was found; SUnit example tests are the practice. Beamtalk's BUnit follows SUnit. Nothing to adopt, and this ADR adds nothing at the Beamtalk language level.

**Akka, Pony, Gleam.** Akka's multi-node testkit injects faults (throttle, blackhole, disconnect) between nodes from a hand-written script. PonyCheck and Gleam's `qcheck` are property libraries without state machines. Adopted from Akka: nothing directly; the fault here is a process kill inside one node.

**Deterministic simulation.** FoundationDB wrote its simulator before its database, and Antithesis runs a whole system under a deterministic hypervisor. Both make every failure replayable, which sampling cannot. The BEAM has no deterministic scheduler: `erl +T` perturbs timing and `+S 1` reduces parallelism, and neither makes a run repeatable. Not adopted; see Alternatives.

**In this repository.** The Rust corpus tier (`just test-corpus`, the ADR 0111 verifier and the agreement proofs run over generated programs) is the same idea on the compiler: generated programs, an invariant, a slow tier off the pull request by default, and a rule that a fix is proved over the corpus and not over the repro. Decisions 4 and 5 copy its shape.

## User Impact

The usual personas (newcomer, Smalltalk developer, BEAM developer, operator) are users of the language. This ADR changes no syntax, no message and no REPL output. Its effect on them is indirect, and its direct effect is on the people who change the runtime.

**Newcomer.** Nothing to learn. The effect is fewer "class not found" answers and fewer lost edits in a long REPL session, which a newcomer cannot diagnose and would read as the language being unreliable.

**Smalltalk developer.** The live image is the thing a Smalltalk developer trusts most and Beamtalk's is spread over processes. The executor model's invariant, the image and the stored source agree after any sequence, is the image-integrity promise stated as a test.

**Erlang/BEAM developer.** PropEr state machines are the idiom this developer expects for OTP code of this kind, and the models are plain Erlang against public functions. One new thing: a failure is a command sequence and a seed, not a line number.

**Operator.** No runtime change, no new process, nothing in a release. The effect is on what a crash does: each model writes down what every call answers during a restart, and tests it.

**A contributor, or an agent session, changing a core.** A change to `beamtalk_object_class`, the registry or the executor can fail a model test with a sequence the author did not think of. The author then replays it, classifies it (decision 6) and either fixes the code or changes the model with a citation. A change to a core's contract now has a second place to update, the model, and that is deliberate.

**Someone writing a new runtime test.** EUnit stays the default (ADR 0159 decision 6). A model is not where a new example goes. A new command or a new reader on an existing model is.

## Steelman Analysis

The cohorts are the people this ADR affects (see User Impact): a contributor, a BEAM veteran, an operator, the maintainer and, where it has a view, a language designer.

### Keep hand-written example tests only

- **Contributor:** "Every test in the suite has a name that says what it checks and fails at a line. A model test fails with a term I have to decode, in code I did not touch."
- **BEAM veteran:** "The two real findings need a crash in a microsecond window. OTP systems survive those by restarting. The hours are better spent on the supervision tree."
- **Operator:** "Nothing here changes what ships. The 206 kill tests already cover the crashes that have happened."
- **Maintainer:** "Four of seven failures were the model. That is a second codebase to keep correct, written against a runtime that is still changing weekly."

### Write the generator in the repository, with no dependency

- **Maintainer:** "No GPL question, no third-party release schedule, no OTP 29 uncertainty. `beamtalk_workspace_edit_interleaving_tests` already does it in 571 lines with seeds."
- **Contributor:** "One less tool. The corpus tier on the Rust side is hand-built and it works."
- **Language designer:** "A generator that knows Beamtalk classes can produce Beamtalk programs, which PropEr's term generators cannot."

### Concuerror only

- **BEAM veteran:** "Sampling found finding 7 once in 3,000 cases. Concuerror would find it in the first run of a four-process test, with the interleaving printed, and can say when there is no race left."
- **Contributor:** "A failing interleaving is exactly reproducible. No replay rate, no flake policy."

### Nightly only, nothing on the pull request

- **Contributor:** "A pull request should fail only for what it changed. A fixed run that passes every day tells me nothing I did not know."
- **Maintainer:** "Zero cost against the 14-minute target, and the nightly already has a triage path."

### Tension points

- The strongest objection is the maintainer's: a model is a second statement of the contract, and it is wrong about as often as the runtime in its first days. The answer given here is that the runtime had no first statement for "what does this call answer during a restart", and the model's wrong guesses were how the answer got written down. That holds only if the model stays small. Decision 7's limit and the three-names, three-selectors pool are what keep it small.
- In-house against PropEr is a real choice, and the licence could force it. What PropEr gives that the 571-line corpus does not is shrinking and the linearizability check. Shrinking took finding 1 from 27 commands to 3. Both are a few hundred lines each to write and harder than that to get right.
- Concuerror and sampling disagree about narrow races, and Concuerror is right about them. It cannot run the real class registry (ETS tables with an heir, a supervisor, the code server), which is where findings 1 and 5 were.
- Nightly-only loses one thing: the model rots. A contract change that breaks the model would be found the next morning by someone else. The decision takes the half of this argument that holds: the parallel property is nightly-only, and the deterministic sequential one stays on the pull request to catch the rot.

## Alternatives Considered

### Keep hand-written example tests only

No new tool; each race gets a test when it is found. Rejected: the three bugs in the Context were found by reading code and by an OTP version scheduling differently, not by a test, and the throwaway found two more windows in a second of machine time in a core that had just been audited. Example tests cannot find a sequence nobody thought of. The objection about cost is answered by scope, not dismissed: two models, not a model per module.

### An in-repository generator and runner

Extend the pattern of `beamtalk_workspace_edit_interleaving_tests`: scripts as a pure function of a seed, a check at the end.

```erlang
%% What the existing corpus does per seed (abridged).
run_seed(Fixture, Seed) ->
    Scripts = scripts(Seed, ?SUBMITTERS, ?OPS_PER_SUBMITTER),
    Results = run_together(Fixture, Scripts),
    check_end_state(Fixture, Scripts, Results).
```

Rejected as the first choice: it has no shrinking and no per-step check, so a failure is "seed 5 disagrees at the end" over twenty operations, and it has no notion of which interleavings are acceptable beyond the end state. Writing those is writing `proper_statem`. It becomes the choice if question 1 below is answered against PropEr, and decision 1's helper module is where it would go, so that the models do not change.

### Concuerror for the two cores

Rejected for these cores, kept for small protocols (decision 8): the registry and the executor rest on ETS tables shared with an heir process, the code server and, for the executor, a port. Concuerror cannot instrument NIF-backed modules and BT-6412's own gate stops at about 100 lines of stubs. Its stated OTP support ends at 23.3.

### `rebar3_proper` and a separate `prop_*` suite

The conventional layout: properties in `test/prop_*.erl`, run by `rebar3 proper`. Rejected: a second runner beside the node-group runner, a second module-discovery rule, a plugin last released in 2020, and a separate CI job with its own build. Calling `proper:quickcheck/2` from EUnit gives the same result inside the run that exists.

### A random seed on every pull request

More sequences explored per day, for free, and no reliance on pinning PropEr's generator. Rejected: a pull request would fail on a sequence unrelated to its diff, and the person least able to classify the failure would be holding it. The nightly run explores; the pull request guards.

### Fault injection as a separate property

A "chaos" property that kills random processes while a fixed workload runs, checked only for "the system is still up". Rejected: without the model it cannot say what any answer should be after the kill, which is where every finding above was. Kept as a command inside the models.

### Both properties on the pull request

The first draft of this ADR had it. Rejected for the reason in decision 4: the parallel property is not deterministic under any seed, and it would run several times per pull request.

### Trace-point fault injection (snabbkaffe)

EMQX's `snabbkaffe` checks properties over a trace of events, and can inject a crash or force an order at a named trace point. It is permissively licensed (not re-checked for this ADR), which would avoid question 1, and its injection is deterministic, which sampling is not. Rejected for these cores: the trace points are macros in production code, and ADR 0159 decision 4 rejected test-only hooks in the runtime as a rule. It also does not generate sequences. The idea it shares with the kill-point tests, a fault at a named point, is kept in the enumerated job kills of executor layer 2.

### Controlled or perturbed scheduling

Run the parallel property under `erl +T 9`, or with `erlang:yield/0` injected at message sends, to widen races; or a PULSE-like scheduler for exact replay. Not rejected, not decided: `+T` on the nightly run is one flag and is a measurement in phase 3. A controlled scheduler is a project of its own and is what Concuerror already is.

## Consequences

### Positive
- The two cores get tests that explore sequences and schedules nobody wrote down, with a failure shrunk to a few commands.
- Each model is a short, executable statement of what every call answers during a crash and a restart. The runtime has no such statement today, and decision 6 gives an undecided answer a place to be decided.
- For the two cores, where to kill stops being a hand-made choice per test.
- The pull-request addition is deterministic and costs well under a second per model at the measured rate.

### Negative
- A GPL-3.0-or-later test dependency in an Apache-2.0 repository. It is not distributed, and the question is still open (question 1).
- A model is a second place where a contract change must be made, and in its first weeks it is wrong about as often as the runtime.
- A parallel failure cannot be replayed exactly. Triage costs a replay loop and a classification, and some failures will not replay at all.
- Parallel findings arrive the morning after the change that caused them, for whoever is looking, and not on the pull request that caused them.
- Narrow races are found slowly: once in thousands of cases for one of the findings.
- Fixed generation rests on undocumented PropEr behaviour, guarded by one test.
- Whatever joins EUnit runs in every EUnit job: both pull-request runs, three nightly orders, the OTP window, Windows and cover.
- PropEr's last hex release predates OTP 29. If it does not build cleanly there, the dependency is a git ref and not a hex version.
- The staging is slow on purpose. The executor, which is the core ADR 0157 was written for, gets no model until the registry model has shown its worth.

### Neutral
- No production code changes. The two runtime findings are bugs to file and fix on their own.
- No hand-written test is deleted by this ADR. At most about 35 kill tests become candidates in stage 3, each by its own proof. The interleaving corpus stays unless stage 3 replaces it.
- EUnit stays the default layer for a runtime test. ADR 0159's layer table gains no row; a model is an EUnit test.
- The per-class process is assumed, not questioned.

## Implementation

Staged as decision 9 says; each phase is shippable alone. `/plan-adr` cuts the issues after acceptance. Effort is S/M/L as in the issue labels.

| Stage | # | Phase | Effort | Components | Gate |
|---|---|---|---|---|---|
| 1 | 0 | **Settle open question 1** (licence). File findings 1 and 5 as issues: the two exits as bugs, the "no such class" answer as a contract question | S | none | a recorded answer |
| 1 | 1 | **Dependency and helper.** PropEr in the `test` profile; `beamtalk_test_model` (`check/2`, `replay/3`, pinned generation and its own test, bounded shrinking, the counterexample file); the nightly step, its `ci-table.toml` row and `just test-models-soak` / `just test-models-replay` | M | `runtime/rebar.config`, `beamtalk_test_support`, `Justfile`, `scripts/ci/ci-table.toml`, `nightly.yml`, `ci-triage.yml` | builds without warnings on every OTP in the window (the `rebar.config` change runs the window on that pull request); the Windows `rebar3 eunit` leg passes |
| 1 | 2 | **Registry model**, nightly only, with the by-name readers and the fixture rules of decision 2 | M | `runtime/apps/beamtalk_runtime/test` | the model fails on the parent commits of the BT-6250 and BT-6234 fixes, and on finding 1 on `main`; passes `just test-isolation alone`, `reverse` and `random` beside the other modules |
| 1 | 3 | **Fix or decide findings 1 and 5**, each with its example test (decision 5). Then the sequential property joins the pull request | S to M | `beamtalk_object_class`, `beamtalk_class_builder`, `beamtalk_behaviour_intrinsics` | ten green nights; 100 sequential cases under 1 s under `rebar3 eunit` with cover on a CI runner. One night with `erl +T 9` and one without, compared |
| 2 | 4 | **Executor layer 1** (queue, stub edits), nightly, then the pull request by the same rule. Includes the short restart-gap wait as an argument or application variable | M | `runtime/apps/beamtalk_workspace/test`, `beamtalk_workspace_edit_executor` | fails when the submitter-monitor drop is removed and when `no_wait` is made to queue |
| 3 | 5 | **Executor layer 2** (real edits) and the enumerated job kills | L | the same | covers the corpus's five checks; fails with the journal's roll-forward disabled; its measured cost decides whether the corpus is replaced or kept as the pull-request guard |
| 3 | 6 | **Kill-test review.** For each candidate in decision 3's table: delete with the two proofs, or keep with a one-line reason | M | the seven test modules named there | none; the count deleted is reported |

Documentation: `docs/development/testing-strategy.md` gains a section on model tests (what a model is, the four kinds of failure, the replay command). `AGENTS.md` gains one rule line: a model failure is classified, never re-run.

**Single sources of truth.** `beamtalk_test_model` is the only caller of PropEr and the only reader of `BT_MODEL_CASES` and `BT_MODEL_SEED`. Models wait with `beamtalk_test_wait`, start and stop classes with `beamtalk_test_class`, kill with `beamtalk_test_proc:kill_and_wait/1`, build stub modules with `beamtalk_test_module`, set application variables with `beamtalk_test_boot:with_app_env/4` and quiet the log with `beamtalk_test_log:quietly/1`. They add no helper for any of those. The nightly run uses `eunit-isolation.escript`; there is no second runner. Nothing crosses the Rust and Erlang boundary.

### Open questions

Each has a recommendation. Questions 1 and 2 are decisions; the rest are settled by measurement in the phase named.

1. **Is a GPL-3.0-or-later test-only dependency acceptable in this Apache-2.0 repository?** PropEr is not linked into, bundled with or distributed in any Beamtalk artifact. The model modules include its header and call its functions, and they would sit in the repository under Apache-2.0 headers. Other permissively licensed Erlang projects do this (`ra`, `khepri`); Apache CouchDB chose not to; no written justification from either side was found, and the mailing-list opinions disagree. *Recommendation:* accept it as a test-only dependency, record the decision in `architecture-principles.md` beside the dependency rule it is an exception to, and keep every PropEr call behind `beamtalk_test_model` so that the fallback (the in-repository runner of the Alternatives) replaces one module. If the answer is no, the stages stand with that runner and phase 1 grows from M to L.
2. **What should `update_class/2` answer for a class that is restarting?** Today, "no such class". *Recommendation:* resolve through `ensure_class/1`, as the read paths do since BT-6250, and answer "no such class" only when there is no row. This is finding 1's contract question and phase 3 needs the answer.
3. **What do the executor models cost?** Not measured. Layer 1 has no compile and should be near the registry model's cost. Layer 2 at about 100 ms an edit and ten edits a case is about a second a case, which is nightly-only. *Recommendation:* build layer 1 and measure; decide layer 2's tier, and so the corpus's fate, from layer 2's own first run (phase 5).
4. **Hex 1.5.0 or a git ref of PropEr?** 1.5.0 predates PropEr's OTP 29 CI. *Recommendation:* 1.5.0 if phase 1's window run is clean on OTP 29, because a hex version is what `rebar.lock` and the hex bridge handle today; otherwise a pinned commit, replaced by the next hex release.
5. **Does the model find the bugs already fixed?** Not checked. *Recommendation:* make it phase 2's gate, as written. If the model cannot be made to fail on the pre-fix commits, it is missing the command that matters and is not done.
6. **What does the sequential property cost under cover, in a node group, on a CI runner?** The evidence has none of the three. *Recommendation:* phase 3's gate measures it; the case count drops below 100 before any budget is raised.
7. **Does `+T` widen the races enough to matter?** Not tried. *Recommendation:* the two nights of phase 3, compared on cases-to-first-failure. Adopt the flag for the nightly run only if it is at least twice as fast.
8. **How large is the nightly run?** 20,000 cases per property is a starting figure from one machine. *Recommendation:* set it after ten nights so that the step takes about five minutes, half its timeout.
9. **May an edit overlap a class process that held the executor's slot when the executor died?** The executor's documentation says it can. *Recommendation:* decide it as a contract question before phase 4 asserts anything about it; layer 1 excludes the sequence until then.

## Migration Path

No user-visible behaviour changes and no user code migrates.

Inside the test suite there is one possible migration, in stage 3: if executor layer 2 is fast enough for the pull request, `beamtalk_workspace_edit_interleaving_tests` is replaced by it, its `BT_CORPUS_SEEDS` and `BT_CORPUS_SEED` variables are replaced by `BT_MODEL_CASES` and `BT_MODEL_SEED`, and its line in `scripts/ci/eunit-timeout-allowlist.txt` is removed in the same change. Until then, and otherwise, the corpus stays as it is.

## References
- Related issues: BT-6411 (this ADR), BT-6412 (Concuerror spike), BT-6413 (coverage per runtime module), BT-6234, BT-6250, BT-5923 (the bugs in the Context), BT-5957 (the interleaving corpus), BT-5938 (class row atomic writes), BT-6052 and BT-6066 (test hygiene), BT-6071 (ADR 0159 epic), BT-6232 (runtime complexity audit)
- Related ADRs: [ADR 0157](0157-one-owner-for-live-image-edits-and-request-jobs.md) (edit executor), [ADR 0158](0158-class-row-as-single-store-for-class-facts.md) (class row), [ADR 0159](0159-how-tests-are-built-split-and-run.md) (how tests are built and run, budgets), [ADR 0111](0111-lowered-ir-verifier-for-state-threading.md) (the state-threading verifier the corpus tier runs), [ADR 0154](0154-uat-external-acceptance-gate-for-full-environments.md) (UAT)
- Documentation: `docs/development/testing-strategy.md`, `docs/development/architecture-principles.md` (dependency rule)
- PropEr: <https://github.com/proper-testing/proper>, <https://hex.pm/packages/proper>, `proper_statem`: <https://proper.hexdocs.pm/proper_statem.html>
- Claessen, Palka, Smallbone, Hughes, Svensson, Arts, Wiger, "Finding Race Conditions in Erlang with QuickCheck and PULSE", ICFP 2009: <https://research.chalmers.se/en/publication/125252>
- Hughes and Bolinder, "Testing a Database for Race Conditions with QuickCheck", Erlang Workshop 2011: <https://research.chalmers.se/en/publication/?id=150540>
- Concuerror: <https://github.com/parapluu/Concuerror>, limitations: <https://concuerror.com/faq>
- Common Test `ct_property_test`: <https://www.erlang.org/doc/apps/common_test/ct_property_test_chapter.md>
- `ra` and `khepri` test profiles: <https://github.com/rabbitmq/ra/blob/main/rebar.config>, <https://github.com/rabbitmq/khepri/blob/main/rebar.config>
- Triq: <https://hex.pm/packages/triq>; `rebar3_proper`: <https://hex.pm/packages/rebar3_proper>
- `erl +T`: <https://www.erlang.org/doc/apps/erts/erl_cmd.html>
