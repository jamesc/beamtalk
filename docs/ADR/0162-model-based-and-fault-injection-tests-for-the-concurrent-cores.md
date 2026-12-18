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
| Tests that explore more than one schedule | 0 on 8e555fa. Since then, one: BT-6412's Concuerror test of the job interrupt, behind `just concuerror` and off the pull-request path (#6680, merged 2026-12-18) |
| `exit(Pid, kill)` sites in tests, each written by hand | 206, in 73 files (`grep -rnE 'exit\([^()]*, *kill\)'`; a looser pattern gives 208) |

Every runtime test is one hand-picked sequence run under whichever schedule the machine gives it. The Rust side has `proptest` (`Cargo.toml`) and the state-threading corpus tier. The Erlang side has no property library. It has a few seeded random inputs (`beamtalk_string_tests`) and one generated scenario test, described below.

The races found in the last review round were found by accident. Three appeared because a second OTP version scheduled differently. Others were found by reading the code: `methods` and `respondsTo:` disagreeing after a runtime install (BT-6234), a send by name to a crashed class answering "no such class" (BT-6250), and an install killed part-way leaving the image and the stored source in disagreement (BT-5923, fixed by ADR 0157). Each was fixed, and each fix came with one more hand-written test of the one sequence that had been noticed. The first race found by a tool that explores schedules came from the Concuerror spike (BT-6412) on the day this ADR was written: a job interrupt racing a job that finishes by itself (BT-6414).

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

- **ADR 0159's budgets.** A pull request targets 14 minutes and 78 runner-minutes. An EUnit test has a 1 second budget and a 5 second timeout; a raised timeout needs an allowlist entry. An EUnit module has a 10 second budget. EUnit is moving to node groups (ADR 0159 decision 3, still a shadow run until BT-6084), and the isolation orders already run modules side by side, so a test must not assume it is alone in its node.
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
4. The sequential property runs on every pull request with fixed generation and with each kill settled before the next command. The parallel property, the recovery window and the large random runs are nightly.
5. A failure saves its shrunk command sequence as a file, and that file is what is replayed. A counterexample becomes a permanent example test before the fix merges.
6. A model failure is never re-run to green. It is replayed, classified as one of four things, and acted on.
7. Everything outside the two cores is out of scope, by a stated list.
8. PropEr samples long sequences against the real system; Concuerror (BT-6412) enumerates schedules of short protocols against stubs.
9. The work is staged. The first stage is the registry model; the later stages wait for what the nightly run finds.

### 1. Tool: PropEr `proper_statem`

`proper_statem` generates a list of symbolic calls from a `command/1` generator, runs them against the real system, checks a postcondition after each, and shrinks a failing list to a short one. `parallel_commands/1` generates a sequential prefix and two concurrent branches; `run_parallel_commands/2` runs the branches in separate processes and passes if some interleaving of the observed results is explained by the model (a linearizability check).

| | |
|---|---|
| Licence | GPL-3.0-or-later, no linking exception. Accepted as a test-only dependency on 2026-12-18; see [Open questions](#open-questions), question 1 |
| Latest release | 1.5.0 on hex.pm, 2025-04-02 (the previous one was 2021-05-18) |
| Maintenance | Active: commits on `master` through 2026-10-27, including "Extend CI to 29.1" and OTP 29 warning fixes in May 2026. Those are after 1.5.0 |
| OTP window | The README states OTP 21.3 to 29.1. 1.5.0 was used on OTP 28 for the evidence below. It has not been run on OTP 29 here |
| Parallel state machines | `parallel_commands/1` and `run_parallel_commands/2` are documented and exported in 1.5.0 |

PropEr is added to the `test` profile of `runtime/rebar.config` with an exact version, next to `meck`. It is never in a release: the test profile is not part of the bundle.

**Properties run from EUnit, not through a plugin.** A property is called from an ordinary `_test_` function, so it runs wherever EUnit runs (today one `rebar3 eunit` node for `test-runtime`, with ADR 0159 decision 3's node groups still a shadow run until BT-6084), under the same timeout rule, and is found by the same module discovery. `rebar3_proper` is not adopted: its last release is from 2020, it adds a second runner beside the node-group runner, and ADR 0159 decided against a second runner.

**One shared helper.** A new `beamtalk_test_model` module is the only place that calls PropEr. It cannot sit in `beamtalk_test_support/src` with the other helpers: that directory is compiled in the default profile and checked by dialyzer, and PropEr exists only in the `test` profile. It goes in `beamtalk_test_support/test/`, which already holds a non-test helper (`beamtalk_test_support_dummy_server`), is compiled only for tests, is not dialyzed, and is on the isolation runner's code path. Phase 1's gate includes `just build` and `just dialyzer` passing unchanged. It sets the case count, pins or prints the seed, bounds shrinking, saves a counterexample and replays one. If the interleaving corpus is later replaced (stage 3), its seed plumbing moves there, so there is one seed convention and not two.

**A model module includes no PropEr header and calls no PropEr function.** It exports the plain state-machine callbacks (`initial_state/0`, `command/1`, `precondition/2`, `next_state/3`, `postcondition/3`) and builds its generators through functions of `beamtalk_test_model` (`oneof/1`, `elements/1`, `call/3` and the like), which wrap `proper_types`. PropEr's macros (`?FORALL`, `?LET`) expand into the module that uses them, so they are used in `beamtalk_test_model` only. That keeps the code that touches a GPL library to one module, and it is the condition the licence decision was made on (question 1). `beamtalk_test_model` includes `proper.hrl` before `eunit.hrl` if it needs both: both define `?LET`, and EUnit's definition is the guarded one.

```erlang
%% runtime/apps/beamtalk_runtime/test/beamtalk_class_registry_model_tests.erl (proposed)
-include_lib("eunit/include/eunit.hrl").

%% No PropEr include: generators come from beamtalk_test_model.
command(S) ->
    M = beamtalk_test_model,
    M:oneof([
        M:call(?MODULE, define, [name(), selectors()]),
        M:call(?MODULE, kill, [name()])
        | reader_commands(S)
    ]).

%% 100 sequential cases, pinned generation (decision 4). check/2 skips it
%% (and says so) until the model is enabled for pull requests (stage 1, phase 3).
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
| `remove(Name)` | the class removal's own order: `beamtalk_class_monitor:unwatch/1`, then a stop of the class process | the class is gone | answers `ok` |
| `kill(Name)` | `exit(Pid, kill)`, then wait for the `'DOWN'` and nothing else | a class with a module is restarted from it and loses its runtime redefinitions; a class without a module is removed (BT-4646) | none: two killers may both find the process alive |
| `lookup(Name)` | `beamtalk_class_registry:ensure_class/1` | none | a pid exactly when the class exists |
| `methods(Name)` | `ensure_class/1`, then `beamtalk_object_class:methods/1` | none | the model's selectors |
| `responds(Name, Sel)` | `ensure_class/1`, then `beamtalk_object_class:has_method/2` | none | `Sel` is one of the model's selectors |

**The monitor is a third actor.** `beamtalk_class_monitor` restarts a killed class on its own, and it is not a command. The model treats a kill and the restart as one step. That is sound only for callers that resolve the class by name through the recovering resolver, because they either see the old process or wait for the new one. So a reader or writer command is one step only when its entry point takes the class name and resolves it itself. A call that takes a class object or a pid reads the row by that pid, and is modelled as two commands, resolve and then use, with a kill allowed between them. Finding 6 of the Evidence is what counting those two as one looks like.

**The invariant** is the issue's "every reader sees one consistent row", made checkable: every answer of a reader equals what the model says at some point between the reader's call and its return. In the sequential property that is one point. In the parallel property it is PropEr's linearizability check.

**What the first implementation changes from the throwaway.** The readers become the reflection entry points of `beamtalk_behaviour_intrinsics` that BT-6234 was about (`methods`, `selectors`, `includesSelector:`, `respondsTo:`, `>>`), each with the same postcondition; this is part of the first version and not an extension. Most of them take a class object and read by pid (`classMethods/1` does); only the `...FromName` functions take a name. So each is modelled by the rule above: one command where the runtime resolves the name, two where the caller holds the class object. A killed class with a real backing module comes back with that module's compiled selectors, not with none: the empty list in the code below is right only for the throwaway's stub modules. Later additions, each a command: a superclass edge (inherited selectors, `canUnderstand:`), class-side methods, rename. The restart limit is not modelled, because it depends on a time window.

**Fixture rules, because the node is shared with other test modules.** Class names are unique to the model. Stub modules are built with `beamtalk_test_module`. The kill command is `beamtalk_test_proc:kill_and_wait/1`. Three rules come from how the runtime keeps restart state:

- *The restart limit.* `beamtalk_class_monitor` reads its limit once, in `init/1`, and keeps a crash history per class in its own state, so lifting the limit with `beamtalk_test_boot:with_app_env/4` reaches `beamtalk_class_restart_limit` and not a monitor that is already running. The throwaway started its own monitor after setting the variable; a model in a shared node cannot. So the limit is not lifted. Every case starts clean instead: before each generated case, and in teardown, each model class is removed by name the way the runtime removes a class: `beamtalk_class_monitor:unwatch/1` (which drops the monitor's history for that class), then a deliberate `gen_server:stop/1` of a live class process, whose `terminate/2` removes the registration, the metadata row and the `beamtalk_class_restart_limit` history (`beamtalk_object_class_teardown:remove_registration/2`). A class that is already dead with its row left behind (the state a kill leaves) has its registration removed directly, through the same teardown function. `beamtalk_test_class_teardown:stop_class_process/1` is not used for this: it takes a pid, ignores a dead one, and kills, which skips `terminate/2` and leaves the row, so the next case's `ensure_class/1` would restart the class from it. The generator allows at most two kills of one class per case, under the limit of three. Without the per-case reset a case's answers would depend on the cases before it, and neither shrinking nor replay would be sound.
- *Log output.* `beamtalk_test_log:quietly/1` sets the node's primary log level for the length of the call and restores it, with a guard for a killed caller. That is node-wide, so it wraps one case and not the whole property, and it is the same cost the existing kill tests pay.
- *Teardown order.* Unwatch, deliberate stop (or direct removal of a dead class's row), then `beamtalk_test_wait:sync/1` on the monitor, then unload the stubs, so that no queued `'DOWN'` restarts a model class in the next module's time.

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
- *Commands:* `submit(Wait)` with `infinity`, `no_wait` or `{deadline, Ms}`; `submit_nested` from inside an edit; `submit_from_class_process`; `kill_submitter`; `kill_executor`; `queued()`.
- *Postconditions:* edits submitted as jobs never overlap; started edits run in submission order; an edit whose submitter died before it started never runs; an edit that started finishes although its submitter was killed; `no_wait` is refused exactly when something is running or queued; after any sequence the queue drains and the next edit runs at once.
- *Not in this layer:* `kill_job` and `interrupt`. What a killed or interrupted job leaves depends on its commit claim (`beamtalk_workspace_install_job:claim_commit/0`) and its journal markers, which only a real install writes. A killed stub is simply gone, so a stub cannot test roll-forward. Both belong to layer 2.

Three things in the executor as it is today shape this layer, and each is settled before the model asserts on it:

- *Executor kills are rationed.* `beamtalk_workspace_sup` allows 5 restarts in 10 seconds. The fixture starts the executor and the job supervisor under a supervisor of its own with a high intensity, and the generator allows at most one `kill_executor` per case.
- *The restart gap.* While the executor restarts, `run/2` polls for up to two seconds. The model passes a short wait in, which needs the wait to be an argument or an application variable; that is the small production change ADR 0159 decision 4 already asks for in a timeout path.
- *A class process holding the slot.* The executor's own documentation says that after an executor death a new edit can overlap a class process that held the slot. "Edits never overlap" is therefore asserted for jobs only, and whether the class-process overlap is acceptable is a contract question for decision 6, not something the model decides.

**Layer 2: the image and the stored source.** Real edits through the compiler.

- *Abstract state:* for each class of a small pool, the set of selectors it should have.
- *Commands:* save a method, remove a method, load a file, install a protocol, rename a class, remove a class, register through `ClassBuilder`, and interrupt the request before and after the job's commit claim.
- *Job kills are enumerated, not sampled.* The journal has six markers. A table-driven test kills the job at each marker for each kind of edit and checks the invariant after recovery. That is a finite set, and sampling it would only find its members slowly.
- *The invariant* is the issue's "the image and the disk agree after every sequence", checked after every command at quiescence and not only at the end: a selector is live in the image exactly when it is in the stored source, both equal the model's set, and the ChangeLog has one entry per edit that the model says landed.

Layer 2 covers the same property as `beamtalk_workspace_edit_interleaving_tests`, with its scenario, its scripts and its five end-state checks as the model's commands and postconditions. That test runs on every pull request today. It is deleted, with its timeout allowlist line, only when layer 2 runs on the pull request too; if layer 2 is too slow for that, the corpus stays as the pull-request guard and layer 2 is its nightly form, sharing the scenario code through one module. Two generators that drift apart would be the duplication the repository's rules forbid.

Neither layer was built for this ADR. Their cost is an estimate, and [Open questions](#open-questions) question 3 says how it is settled. Layer 2 is in the last stage (decision 9).

### 3. Fault injection: a generated command, in the same model

"Kill a process at a random step" is a command the generator picks like any other, with its own weight (about one command in ten in the throwaway). It is not a separate property. The reason is in the evidence: the first real finding was a kill followed by an ordinary write, and a separate fault property would need its own copy of the model to say what a write should answer after a kill.

Two rules make the fault usable.

- **The fault is complete when the process is dead, not when the system has recovered.** This is the nightly form; the pull-request form waits for the restart to settle (decision 4). The command waits for the `'DOWN'` and returns (`beamtalk_test_proc:kill_and_wait/1`). The commands that follow run inside the recovery window. Without the wait for the `'DOWN'`, the model cannot say whether a following read came before or after the kill; with a wait for recovery, the window that BT-6250 was about is never tested.
- **The model says what a kill does to the state.** For the registry: a restart from the module, or a removal. For the executor: nothing for a kill of the submitter after the edit started, a dropped edit before, and a roll-forward for a kill of the job.

Which process a kill command may target is fixed per model: the class process for the registry; the submitter, the install job and the executor for the executor model. `beamtalk_class_monitor`, `beamtalk_class_sup` and the ETS heir are not targets in the first version.

**The 206 hand-written kills.** The models make none of them redundant on the day they land. They are candidates only where the kill is of a process the model also kills:

| Test modules | Kill sites | Disposition |
|---|--:|---|
| `beamtalk_class_registry_tests`, `beamtalk_class_in_caller_tests`, `beamtalk_class_instantiation_tests`, `beamtalk_behaviour_intrinsics_tests` | 23 | candidates once the registry model has the readers above and the later commands (superclass edge, class side, rename) |
| `beamtalk_workspace_edit_executor_tests`, `beamtalk_workspace_install_job_tests`, `beamtalk_repl_loader_tests` | 12 | the executor and submitter kills are candidates for layer 1; the tests that kill at a named point stay, because they are deterministic at a point the generator only reaches by chance |
| Everything else: supervisors (23), actors (11), announcements (11), IO capture, tracing, sessions, the WebSocket handler, and the rest | 171 | out of scope (decision 7); unchanged |

So at most about 35 of 206. The 206 count only literal `exit(Pid, kill)`; another 90 call sites kill through `kill_and_wait`, and the same rule applies to them. A hand-written kill test is deleted only when two things are shown in the pull request that deletes it: the model generates its sequence (the command set covers it), and the model fails when the fix that the test guards is reverted. Otherwise it stays. The count is a ceiling, not a target.

### 4. Where it runs, and for how long

| | Pull request and push to `main` | Nightly |
|---|---|---|
| What | The **sequential** property of each model that is green (decision 9) | The sequential and the **parallel** property of every model |
| Where | Inside EUnit, as an ordinary test | The same test modules, run by `eunit-isolation.escript` with `BT_MODEL_CASES` set, as a job in `nightly.yml` beside `eunit-isolation`, on the newest OTP of the window |
| Cases | 100 | 20,000 per property to start; set from the first ten nights |
| Generation | Fixed | Random; the seed is printed first |
| Purpose | The model still compiles and still matches the runtime's contract on the same sequences as yesterday (the same only while the generator is unchanged: a new command or weight re-rolls all of them) | Find new sequences and new schedules |
| On failure | Fails the pull request | Fails the nightly job and prints the counterexample term in the log; `ci-triage.yml` files the issue from the log. It does not replay: the person who picks the issue up does (decision 6) |

**Why only the sequential property on a pull request.** A pull request should fail for what it changed. A sequential property with fixed generation is close to a deterministic test, with one exception that the evidence itself shows: after a kill, `beamtalk_class_monitor` restarts the class from its own process while the test's next command runs, and finding 1 was found by a sequential run for that reason. So the kill command has two forms. On a pull request it waits, with `beamtalk_test_wait`, until the class is a live process again or its row is gone, and only then returns; the sequence is then one process talking to a settled system. In the nightly run it returns at the `'DOWN'` (decision 3), and the commands after it run inside the recovery window. A parallel property is not deterministic, whatever the seed: its schedule is the machine's, and an EUnit test runs several times per pull request and again in every nightly order and on every OTP (see Constraints). A parallel failure on an unrelated pull request would leave its author with a red run and, under decision 6, no permitted re-run. So the parallel property never runs on a pull request. The cost is stated plainly: the pull request no longer tests the recovery window at all, and finding 1 would have been a nightly finding, not a pull-request one.

**How generation is fixed.** `proper:quickcheck/2` in 1.5.0 has no seed option; its seed defaults to the clock. It does not reseed a process whose `rand` state is already set, so seeding `rand` before the call pins generation. That was checked for this ADR (two runs seeded alike generated the same 50 command lists; a different seed generated different ones), and it is undocumented. `beamtalk_test_model` owns the mechanism and has a test that two pinned runs generate the same sequences, so a PropEr release that changes it fails that test and not a model. The fallback is a checked-in file of generated command lists, run with `proper_statem:run_commands/2`.

**The budget.** The registry throwaway took 0.11 to 0.17 seconds per 100 sequential cases (see Evidence). That would fit the 1 second per-test budget with no timeout allowlist entry, but it excludes the per-case reset, the per-case `quietly/1` and the settled kill (which waits through `beamtalk_test_wait`'s 5 ms polls), so the real figure is unmeasured. It was also measured without cover and outside `rebar3 eunit`; the number under both is the first implementation issue's to measure, and a property that cannot run 100 sequential cases in a second on a CI runner runs fewer or runs nightly only. No budget of ADR 0159 is raised.

**Shrinking is bounded on the pull request.** A failing property that is still shrinking when EUnit's 5 second timeout fires prints nothing. On a pull request the helper writes the unshrunk failing case before shrinking starts and passes `{max_shrinks, N}` with a small N. Full shrinking happens in the nightly run or locally, from the saved case.

**The nightly run is not a second runner.** It is the model test modules, run one per fresh node by the script that already does that, with `BT_MODEL_CASES` and optionally `BT_MODEL_SEED` in the environment. Each model module carries one raised EUnit timeout for that mode, with its line in `scripts/ci/eunit-timeout-allowlist.txt`. It is a `nightly.yml` job that calls a `.github/actions/beam-suite-*` action and a `just test-models-soak` recipe. It has no row in `scripts/ci/ci-table.toml`, which holds one row per `ci.yml` job. The soak step has its own timeout, set in phase 1 from the case count (question 8), separate from the job's, because a nightly job builds for itself first. At the measured rate, 20,000 parallel cases of the registry model take about a minute.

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

The nightly job prints the term in its log, where `ci-triage.yml` can read it (that workflow reads logs and cannot download artifacts), and also uploads the file. `beamtalk_test_model:replay/3` runs one saved case N times and reports how many failed. A sequential case in the settled form fails every time or is not a counterexample; one with a kill in the nightly form may not, and is replayed like a parallel one. In the throwaway, a shrunk parallel counterexample failed 497 of 500 replays.

**From counterexample to permanent test.** Before the fix merges, the counterexample becomes an example test in the core's own `_tests` module:

- A sequential counterexample is written out as the plain calls it shrank to. Three commands in the first finding below.
- A parallel counterexample is written as a deterministic test that forces the interleaving, by parking a process at a named point the way `t_kill_mid_install_consistent` does, or with `beamtalk_test_wait:sync/1`. A replay loop is not a regression test: it passes sometimes on broken code.
- The fix's pull request shows the example test failing before the fix. This is the rule the repository already applies to a state-threading fix.

The pinned pull-request generation is not changed to make room for a fix.

### 6. Flakiness policy

A model test that fails one run in fifty is one of four things. Which one is decided by replay and by the written contract, and never by re-running the job until it is green.

1. **Replay** the saved counterexample 200 times on the commit that failed. Triage in CI does not do this (`ci-triage.yml` is triage only, with no reproduction); the replay and the classification are done by whoever takes the issue it files, with `just test-models-replay`.
2. **Classify.**

| Kind | How it is told | Action |
|---|---|---|
| **Runtime bug** | The runtime's answer contradicts its own documented contract, or two of its own answers contradict each other | An issue with the counterexample and the replay rate; the example test of decision 5; the fix |
| **Contract gap** | The runtime did what its documentation says, and the model expected more (a reader that exits `noproc` for a removed class, where the doc says it does) | The model's wrapper changes, with a comment that cites the documentation |
| **Contract undecided** | The documentation does not say what the call answers in this state, or says something that reads as an oversight (`update_class/2` answering "no such class" for a class that is restarting, which was the first such question, is answered in question 2 and is fixed by BT-6419) | An issue that asks the question. The maintainer answers it, the answer goes into the function's documentation, and the case becomes one of the two rows above. Until then the generator does not produce the sequence, with the issue linked at the line that excludes it |
| **Model bug** | The model's own state or postcondition is wrong (two killers both answering `killed`) | The model changes. No runtime change |

3. **If it does not replay** (0 of 200), the counterexample is kept on an issue labelled as a model flake, and the property keeps running. Three such issues on one property without a classification stop that property's nightly run until one is classified. That is the only quarantine, it is per property, and it needs the three issue links in the line that does it.

A wrapper may not retry a runtime call to hide a race, except where the contract says the caller is expected to retry, and then the retry is in the wrapper with the citation. The throwaway broke this rule on purpose to keep going past its first finding, and the residual failure rate it left (about one parallel case in 3,000 to 4,000) is what a hidden race looks like from outside.

There is no `flaky` annotation, no automatic retry and no allowlist of known failures.

### 7. Scope limit

Modelled: the class registry and class row, and the edit executor with its job and journal. Not modelled, and why:

| Area | Why not | What covers it |
|---|---|---|
| Actor message dispatch, mailboxes, futures, call timeouts | The state is the user's program; there is no small model of "an actor" | BUnit. BT-6412 tried an actor's call with a timeout under Concuerror, and it failed the spike's stub gate |
| Supervisors and `Supervisor` classes | OTP's supervisor is the mechanism, and it is OTP's to test | The existing supervisor tests, with their 23 kills |
| Hot reload state migration (`beamtalk_hot_reload`, shape versions) | The result depends on user data and `code_change`; the model would be the feature | Its own tests, and ADR 0157's kill-during-reload gate test |
| REPL sessions, the WebSocket handler, request jobs (ADR 0157 Part B) | A protocol with clients; the surface is the wire | `tests/repl-protocol`, the parity tests |
| Distribution, `pg`, cluster | More than one node | `test-cluster`, UAT (ADR 0154) |
| The compiler port and `code_server` | Not Beamtalk's concurrency; both serialise their callers | Used as they are by executor layer 2 |
| `persistent_term` shadow flags and static-call maps, the derived cache | Caches of the row. A stale cache shows as a wrong reader answer in the registry model once dispatch is a reader command, which is how they are covered: through the answer, not as a model of their own | The registry model's extensions |
| The class restart limit | Time-windowed | Its own tests, with a shrunk window |

BT-6413 (coverage per runtime module, a companion issue of this ADR) reports line coverage for every runtime module, in and out of this list. It is a measurement and not a gate, and it says where example tests are thin; it does not widen the scope of the models.

A third model is a new decision, made by amendment to this ADR with the same three things: state, commands, postconditions.

### 8. Relationship to Concuerror

This ADR has two companion issues, filed with it: BT-6412, the Concuerror spike on three small protocols, and BT-6413, the coverage report per runtime module (decision 7). BT-6412 was a time-boxed spike on Concuerror for three short protocols, with a gate of about ten minutes of exploration and about 100 lines of stubs per target. It reported on 2026-12-18:

| Target | Result |
|---|---|
| The job registry's interrupt racing a job that finishes by itself | Ran: about 3 seconds, 19 interleavings to the first error, about 50 lines of scaffolding. Found a real ordering bug (BT-6414, the verdict reaching the owner after the job's `'DOWN'`), since fixed (#6679). The test is merged behind a `just concuerror` recipe, under `runtime/concuerror/` and off the pull-request path (#6680). It is not under `runtime/test/`: rebar3 compiles that directory into every EUnit run, and the spike's stub modules shadowed the real ones there |
| An actor's synchronous call with a timeout | Failed the gate: the real path goes through telemetry, class resolution, call-stack context and the error modules, more than 100 lines of stubs |
| The install journal's write, kill and recover | Failed the gate: the recovery rule calls about eight modules (ChangeLog, loader support, activation, recheck, the code server). The journal bookkeeping alone was about 40 lines and is the trivial part |

Concuerror was built from `parapluu/Concuerror` at `0cbd2fc` (June 2026, untagged) and ran on OTP 28.5; OTP 29 was not checked. One seam was needed: Concuerror rejects `process_info(Pid, parent)`, so the spike's build copies the module with that call swapped, and production code is untouched. The spike recommends Concuerror as a local-only tool for small message protocols, not nightly yet, and filed four more such protocols as follow-ups (BT-6415 to BT-6418: the bounded-wait stop, test-run stops, the ETS heir handoff, `beamtalk_local_pg`).

The two tools answer different questions.

| | PropEr state machines (this ADR) | Concuerror (BT-6412) |
|---|---|---|
| Input | Generated sequences of 1 to about 40 commands | One short test, written by hand |
| Schedules | Whatever the scheduler does, sampled many times | Every interleaving, up to a preemption bound |
| System | The real one: ETS, the code server, the class supervisor, the compiler port | A few instrumented processes; NIFs cannot be instrumented, timeouts are not timed |
| Finds | Wrong answers after unusual sequences, and races wide enough to hit by sampling | Races of any width in a small protocol, with the exact interleaving |
| Says "no bug" | Never | Yes, for that test and that bound |

**The division.** The models own the two cores end to end. Concuerror owns message protocols of at most four processes that can be isolated with few stubs, which the spike showed means protocols whose processes mostly talk to each other: the job interrupt and the BT-6415 to BT-6418 list. The spike's result moves one thing onto the models. The install journal failed the gate, so nothing checks its write, kill and recover rule exhaustively; executor layer 2's enumerated job kills (a kill at each of the six markers, for each kind of edit) and the two existing kill-point tests are its coverage. That makes the enumerated kills part of layer 2's first version, not an extension.

**The hand-off.** A parallel counterexample that replays rarely (under 1 in 20) and involves at most four processes, no port and no call into the class registry or the compiler is a candidate Concuerror test: PropEr found that a race exists, and Concuerror can give the interleaving. The spike's experience is that most registry races will not qualify, because a class process calls into ETS, the code server and the class supervisor. A Concuerror finding becomes an example test under decision 5, the same as a PropEr one.

Concuerror's README states OTP 20.3 to 23.3 and its last hex release is from 2020, but a build from its default branch ran on OTP 28.5 in the spike. Concuerror is a local tool built from a pinned commit, not a rebar dependency, and this ADR does not depend on it.

### 9. Staging

The evidence supports the registry model. It does not yet support the rest, so the rest waits for it.

| Stage | What | Starts when |
|---|---|---|
| **1** | PropEr and `beamtalk_test_model`. The registry model: both properties nightly from the day it lands; the sequential property on the pull request once finding 1 of the Evidence is fixed (BT-6419) and the nightly run, both properties, has been green for ten nights | Acceptance |
| **2** | Executor layer 1, nightly; on the pull request (sequential) by the same rule | Stage 1's nightly run has produced findings and each is classified. If it has produced none in thirty nights, this ADR is revisited before more is built |
| **3** | Executor layer 2 with the enumerated job kills; the decision on the interleaving corpus; the kill-test review of decision 3; the Concuerror hand-off of decision 8 | Stage 2 is on the pull request (the `just concuerror` recipe of BT-6412 has merged, #6680) |

A model cannot merge into the pull-request run while it fails on `main`. The registry model as the throwaway had it does fail on `main`, on finding 1. The fix is BT-6419, an issue of its own with its own example tests, and it does not wait for the model. If the model lands first, it lands nightly-only and red, and goes green when BT-6419 merges. If BT-6419 merges first, the model lands green, and stage 1 confirms that it fails on the commit before the fix and passes after it. Either way the sequential property joins the pull request only after that.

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
| 1 | 77 sequential cases | `define(A, _)`, `kill(A)`, `redefine(A, _)` | **Runtime finding, in part a contract question.** `beamtalk_object_class:update_class/2` resolves the class with `whereis_class/1` and then calls the pid. Three forms appeared. An exit `noproc` when the class dies between the lookup and the call, and (in the parallel run) an exit `normal` when it races a deliberate removal: the function's spec has no exit, so these are bugs. `{error, {class_not_found, A}}` for a class that exists and is restarting: the code returns it on purpose for an unregistered name, and whether a restarting class should get it was a contract question (decision 6), since decided: it should not (question 2). `beamtalk_class_builder:start_or_update/2` reaches all three on the reload path, after `start/2` answered `already_started`. It is the write-side case of BT-6250, which fixed the read side. BT-6419 carries the fix |
| 2 | 95 sequential cases | `define(A, _)`, `kill(A)`, `define(A, _)` | **Model bug.** The model said a second `define` of a crashed class answers "already there". The runtime starts it fresh, which is what `start_or_update/2` relies on. The command became register-or-update |
| 3 | 23 parallel cases | `define(C, _)`, then `kill(C)` beside `kill(C)` | **Model bug.** Two killers both found the process alive. The kill's answer is not part of the contract |
| 4 | 189 parallel cases | `kill(B)` beside `define(B, _)` | **Contract gap.** `start/2` answered `{error, killed}`: the kill landed inside `init/1`. A separate probe killed a starting class 300 times; all 300 died before the row was published and left nothing behind. A kill later in `init/1`, after the row is published and before `beamtalk_class_monitor:watch/2`, was not reached and is not ruled out |
| 5 | under 300 parallel cases (count not recorded) | `define(B, _)`, then `kill(B)` beside `remove(B)`, `redefine(B, _)` | **Model bug: the wrapper did not remove the way the runtime does.** The throwaway's `remove` called `gen_server:stop/1` on a watched class. A stop that loses a race with a crash exits, and the monitor restarts the class, so the removal did not happen. The runtime's own removal calls `beamtalk_class_monitor:unwatch/1` before the stop for exactly this reason (`beamtalk_behaviour_intrinsics.erl`, the class removal), and `beamtalk_test_class_teardown:stop_class_process/1` does the same in tests (BT-3810). What is left for the real path is narrower and was not reproduced: the stop there is still a bare `gen_server:stop/1`, which exits if the class dies between the unwatch and the stop. BT-6420 tracks that case |
| 6 | under 300 parallel cases (count not recorded) | `kill(B)`, `methods(B)` beside `remove(B)` | **Contract gap.** `methods/1` exits `noproc` for a pid whose class was removed. `beamtalk_object_class_read:instance_methods_safe/1`, which `methods/1` calls, documents the exit |
| 7 | between 2,700 and 3,000 parallel cases in one series of runs, and 3,959 in another | `define(B, _)`, then `define(B, _)` beside three `kill(B)` | Finding 1 again, past the two retries the wrapper had been given. This counterexample failed 497 of 500 replays. BT-6419 covers it |

Also one scaffolding bug (the `remove` wrapper did not expect the exit shape of a stop that was killed).

**What the numbers say.**

- One runtime finding (finding 1, seen twice) in a core that had two audits and two bug-fix issues in the same fortnight, from 290 lines and about a second of machine time. It is not severe: it needs a crash at the same moment as a reload. It is the kind the issue describes, a window nobody wrote a test for.
- Five of the seven failures were the model or the contract, not the runtime. One of them (finding 5) was the model removing a class in a way the runtime deliberately does not, which is the wrapper-fidelity risk of decision 2 in its plainest form. That ratio is the real cost of a model, and it is paid mostly in the first days. It is also the product: after it, the model is a written statement of what each call answers after a crash, which the runtime did not have.
- Sequential cases with a kill command found the first bug. The parallel property was needed for findings 3 to 7.
- Shrinking worked: 27 sequential commands to 3, and a parallel case of 20 commands to 3.
- Sampling is slow at narrow races. Finding 7's sequence was generated once in about 3,000 cases, and then failed almost every replay. A 100-case run would not have found it; a nightly run of 20,000 would, most nights.

**What it did not show.**

- It did not drive `beamtalk_behaviour_intrinsics`, so it could not have found BT-6234. The extensions in decision 2 are for that.
- It was not run against the commits before the BT-6250 and BT-6234 fixes. Whether the model would have found those two bugs is not known. The implementation's first gate is that check.
- It was not run on OTP 29, on a CI runner, under cover, or inside an EUnit node group beside other modules. It started its own class monitor with the restart limit lifted and silenced the logger for the whole run; the fixture rules of decision 2 allow neither, and the per-case reset they require instead was not measured.
- It never pinned generation. The seeding mechanism of decision 4 was checked separately, on generation only.
- No edit executor model was built. Its cost is estimated from ADR 0157's measurements, not measured.

## Prior Art

**QuickCheck state machines and PULSE (Erlang).** The technique is Quviq QuickCheck's `eqc_statem`. Claessen and others, "Finding Race Conditions in Erlang with QuickCheck and PULSE" (ICFP 2009), added parallel command sequences checked for linearizability and a user-level scheduler, PULSE, to make schedules repeatable. Hughes and Bolinder, "Testing a Database for Race Conditions with QuickCheck" (Erlang Workshop 2011), found five races in `dets` this way, in code that had been in production for over a decade. Quviq QuickCheck is commercial and PULSE is part of it. Adopted: the method. Not adopted: the product.

**PropEr.** The open implementation of the same interface, including `parallel_commands`. It has no controlled scheduler, so a parallel failure is sampled, not replayed; decisions 5 and 6 are built around that. RabbitMQ's `ra` and `khepri` (both Apache-2.0 and MPL-2.0) carry PropEr in their test profiles. Apache CouchDB removed it over the licence. Erlang/OTP's Common Test ships `ct_property_test`, which runs a property under QuickCheck, PropEr or Triq, whichever is installed.

**Triq.** Apache-2.0, which would settle the licence question. Its last release is 1.3.0 from 2018. Not adopted: the repository's dependency rule excludes unmaintained packages, and a parallel state-machine runner could not be confirmed.

**Elixir.** `StreamData` (Apache-2.0, maintained) has generators and shrinking and no state machines. `PropCheck` wraps PropEr and inherits its licence. Neither adds anything for an Erlang test suite.

**Concuerror.** Stateless model checking of Erlang programs (BSD-2-Clause). Tried in this repository by BT-6412; see decision 8.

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
- **BEAM veteran:** "The one real finding needs a crash in a microsecond window. OTP systems survive those by restarting. The hours are better spent on the supervision tree."
- **Operator:** "Nothing here changes what ships. The 206 kill tests already cover the crashes that have happened."
- **Maintainer:** "Five of seven failures were the model or the contract. That is a second codebase to keep correct, written against a runtime that is still changing weekly."

### Write the generator in the repository, with no dependency

- **Maintainer:** "No GPL question, no third-party release schedule, no OTP 29 uncertainty. `beamtalk_workspace_edit_interleaving_tests` already does it in 571 lines with seeds."
- **Contributor:** "One less tool. The corpus tier on the Rust side is hand-built and it works."
- **Language designer:** "A generator that knows Beamtalk classes can produce Beamtalk programs, which PropEr's term generators cannot."

### Concuerror only

- **BEAM veteran:** "Sampling found finding 7 once in 3,000 cases. Concuerror would find it in the first run of a four-process test, with the interleaving printed, and can say when there is no race left."
- **Contributor:** "A failing interleaving is exactly reproducible. No replay rate, no flake policy. And it has a record here: BT-6412 found BT-6414 in three seconds with 50 lines of scaffolding."

### Nightly only, nothing on the pull request

- **Contributor:** "A pull request should fail only for what it changed. A fixed run that passes every day tells me nothing I did not know."
- **Maintainer:** "Zero cost against the 14-minute target, and the nightly already has a triage path."

### Tension points

- The strongest objection is the maintainer's: a model is a second statement of the contract, and it is wrong about as often as the runtime in its first days. The answer given here is that the runtime had no first statement for "what does this call answer during a restart", and the model's wrong guesses were how the answer got written down. That holds only if the model stays small. Decision 7's limit and the three-names, three-selectors pool are what keep it small.
- In-house against PropEr is a real choice, and the licence could force it. What PropEr gives that the 571-line corpus does not is shrinking and the linearizability check. Shrinking took finding 1 from 27 commands to 3. Both are a few hundred lines each to write and harder than that to get right.
- Concuerror and sampling disagree about narrow races, and Concuerror is right about them. It cannot run the real class registry (ETS tables with an heir, a supervisor, the code server), which is where finding 1 was, and BT-6412 showed the same for the install journal. The two tools found one real bug each on the same day, in different places, which is the division of decision 8 rather than a contest.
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

Rejected as the first choice: it has no shrinking and no per-step check, so a failure is "seed 5 disagrees at the end" over twenty operations, and it has no notion of which interleavings are acceptable beyond the end state. Writing those is writing `proper_statem`. It becomes the choice if the answer to question 1 is ever reversed, and decision 1's helper module is where it would go, so that the models do not change.

### Concuerror for the two cores

Rejected for these cores, kept for small protocols (decision 8): the registry and the executor rest on ETS tables shared with an heir process, the code server and, for the executor, a port. Concuerror cannot instrument NIF-backed modules. BT-6412 measured this rather than predicting it: the install journal, the smallest piece of the executor core, failed the spike's 100-line stub gate because its recovery rule calls about eight modules, while the job interrupt, a protocol of a few processes messaging each other, ran in 3 seconds with 50 lines and found a bug.

### `rebar3_proper` and a separate `prop_*` suite

The conventional layout: properties in `test/prop_*.erl`, run by `rebar3 proper`. Rejected: a second runner beside the node-group runner, a second module-discovery rule, a plugin last released in 2020, and a separate CI job with its own build. Calling `proper:quickcheck/2` from EUnit gives the same result inside the run that exists.

### A random seed on every pull request

More sequences explored per day, for free, and no reliance on pinning PropEr's generator. Rejected: a pull request would fail on a sequence unrelated to its diff, and the person least able to classify the failure would be holding it. The nightly run explores; the pull request guards.

### Checked-in command sequences as the pull-request form

Generate a set of command lists once, check the file in, and have the pull request run exactly those with `proper_statem:run_commands/2`; regenerate on purpose. It is deterministic by construction, readable in a diff, and relies on nothing undocumented in PropEr. Not chosen as the first form, and kept as the stated fallback of decision 4: a checked-in list does not exercise a new command until someone regenerates it, and a regeneration is a large diff nobody reviews. It becomes the form if the pinning guard test ever fails, or if pinned generation proves to shift for a reason outside the generator (any use of `rand` in the test process between cases moves every later case). Question 10 records the choice.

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
- The pull-request addition is deterministic. Its cost is unmeasured: the throwaway's 0.11 to 0.17 s per 100 cases excludes the per-case reset, the per-case `quietly/1` and the settled kill, and phase 3 measures it.

### Negative
- A GPL-3.0-or-later test dependency in an Apache-2.0 repository, accepted as a written exception to the dependency rule (question 1). It is not distributed. A contributor or adopter whose own policy forbids any GPL dependency is affected all the same, and the answer for them is the one-module boundary.
- A model is a second place where a contract change must be made, and in its first weeks it is wrong about as often as the runtime.
- A parallel failure cannot be replayed exactly. Triage costs a replay loop and a classification, and some failures will not replay at all.
- Parallel findings arrive the morning after the change that caused them, for whoever is looking, and not on the pull request that caused them.
- Narrow races are found slowly: once in thousands of cases for one of the findings.
- Fixed generation rests on undocumented PropEr behaviour, guarded by one test, and every sequence changes when the generator does.
- The pull request does not test the recovery window. A race there is found the next morning.
- Whatever joins EUnit runs in every EUnit job: both pull-request runs, three nightly orders, the OTP window, Windows and cover.
- PropEr's last hex release predates OTP 29. If it does not build cleanly there, the dependency is a git ref and not a hex version.
- The staging is slow on purpose. The executor, which is the core ADR 0157 was written for, gets no model until the registry model has shown its worth.

### Neutral
- No production code changes, except the executor's restart-gap wait becoming an argument or application variable (decision 2, phase 4; it is hard-coded today as 20 polls of 100 ms). Finding 1 is filed as BT-6419 and fixed on its own; the narrow case left by finding 5 is BT-6420.
- No hand-written test is deleted by this ADR. At most about 35 kill tests become candidates in stage 3, each by its own proof. The interleaving corpus stays unless stage 3 replaces it.
- EUnit stays the default layer for a runtime test. ADR 0159's layer table gains no row; a model is an EUnit test.
- The per-class process is assumed, not questioned.

## Implementation

Staged as decision 9 says; each phase is shippable alone. `/plan-adr` cuts the issues after acceptance. Effort is S/M/L as in the issue labels.

| Stage | # | Phase | Effort | Components | Gate |
|---|---|---|---|---|---|
| 1 | 0 | **Record the licence exception** of question 1 in `architecture-principles.md`. Finding 1 is already filed, as one bug: BT-6419 (the two exits and the "no such class" answer for a restarting class, question 2). No phase files it again | S | `docs/development/architecture-principles.md` | the exception is written beside the dependency rule |
| 1 | 1 | **Dependency and helper.** PropEr in the `test` profile; `beamtalk_test_model` (`check/2`, `replay/3`, pinned generation and its own test, bounded shrinking, the counterexample file); the nightly job, its `beam-suite` action and `just test-models-soak` / `just test-models-replay` | M | `runtime/rebar.config`, `beamtalk_test_support`, `Justfile`, `.github/actions`, `nightly.yml` | builds without warnings on every OTP in the window (the `rebar.config` change runs the window on that pull request); the Windows `rebar3 eunit` leg passes |
| 1 | 2 | **Registry model**, nightly only, with the reflection readers of decision 2 in both forms (one command where the runtime resolves the name, resolve-then-use where the caller holds the class object) and the fixture rules of decision 2 | M | `runtime/apps/beamtalk_runtime/test` | the model fails on mutations of current `main` that reintroduce the BT-6250 and BT-6234 bugs (`ensure_class/1` reduced to `whereis_class/1`; the BT-6234 row read reverted), because the parent commits lack `beamtalk_class_restart_limit`, which the per-case reset needs; and on finding 1 (on `main`, or on the parent commit of the BT-6419 fix if that has merged); passes `just test-isolation alone`, `reverse` and `random` beside the other modules |
| 1 | 3 | **Confirm the fix of finding 1.** BT-6419 carries the fix and its example tests, and this phase adds no fix of its own: its issue links to BT-6419 and waits for it. The phase confirms that the model fails on the commit before the BT-6419 fix and passes after it. Then the sequential property joins the pull request | S | `runtime/apps/beamtalk_runtime/test` | the model is red on the parent commit of the BT-6419 fix and green on the fix; ten green nights; 100 sequential cases under 1 s under `rebar3 eunit` with cover on a CI runner. One night with `erl +T 9` and one without, compared |
| 2 | 4 | **Executor layer 1** (queue, stub edits), nightly, then the pull request by the same rule. Includes the short restart-gap wait as an argument or application variable | M | `runtime/apps/beamtalk_workspace/test`, `beamtalk_workspace_edit_executor` | fails when the submitter-monitor drop is removed and when `no_wait` is made to queue |
| 3 | 5 | **Executor layer 2** (real edits) and the enumerated job kills | L | the same | covers the corpus's five checks; fails with the journal's roll-forward disabled; its measured cost decides whether the corpus is replaced or kept as the pull-request guard |
| 3 | 6 | **Kill-test review.** For each candidate in decision 3's table: delete with the two proofs, or keep with a one-line reason | M | the seven test modules named there | none; the count deleted is reported |

Documentation: `docs/development/testing-strategy.md` gains a section on model tests (what a model is, the four kinds of failure, the replay command). `AGENTS.md` gains one rule line: a model failure is classified, never re-run.

**Single sources of truth.** `beamtalk_test_model` is the only caller of PropEr and the only reader of `BT_MODEL_CASES` and `BT_MODEL_SEED`. Models wait with `beamtalk_test_wait`, start and stop classes with `beamtalk_test_class`, kill with `beamtalk_test_proc:kill_and_wait/1`, remove classes by name in setup and teardown with the runtime's own removal (decision 2's fixture rules), build stub modules with `beamtalk_test_module`, set application variables with `beamtalk_test_boot:with_app_env/4` (the executor's restart-gap wait) and quiet the log with `beamtalk_test_log:quietly/1`. They add no helper for any of those. The nightly run uses `eunit-isolation.escript`; there is no second runner. Nothing crosses the Rust and Erlang boundary.

### Open questions

Questions 1, 2 and 10 were decided on 2026-12-18 and are kept here with their answers. The rest are settled by measurement in the phase named.

1. **Is a GPL-3.0-or-later test-only dependency acceptable in this Apache-2.0 repository?** PropEr is not linked into, bundled with or distributed in any Beamtalk artifact; rebar fetches it into the test profile. Other permissively licensed Erlang projects use it this way (`ra`, `khepri`); Apache CouchDB chose not to; no written justification from either side was found, and the mailing-list opinions disagree. *Decided (2026-12-18):* accepted as a test-only dependency, on three conditions. The exception is recorded in `architecture-principles.md` beside the dependency rule. Only `beamtalk_test_model` includes a PropEr header or calls a PropEr function (decision 1), so the fallback, the in-repository runner of the Alternatives, replaces one module. And PropEr never enters a release, a bundle or the default profile. This is a project decision and not a legal opinion. If it is reversed, the stages stand with the in-repository runner and phase 1 grows from M to L.
2. **What should `update_class/2` answer for a class that is restarting?** Today, "no such class". *Decided (2026-12-18):* it resolves through `ensure_class/1`, as the read paths do since BT-6250, and answers "no such class" only when there is no row. All three forms of finding 1 are therefore bugs. BT-6419 carries the fix, which does not wait for the model; phase 3 confirms that the model fails on the commit before that fix and passes after it.
3. **What do the executor models cost?** Not measured. Layer 1 has no compile and should be near the registry model's cost. Layer 2 at about 100 ms an edit and ten edits a case is about a second a case, which is nightly-only. *Recommendation:* build layer 1 and measure; decide layer 2's tier, and so the corpus's fate, from layer 2's own first run (phase 5).
4. **Hex 1.5.0 or a git ref of PropEr?** 1.5.0 predates PropEr's OTP 29 CI. *Recommendation:* 1.5.0 if phase 1's window run is clean on OTP 29, because a hex version is what `rebar.lock` and the hex bridge handle today; otherwise a pinned commit, replaced by the next hex release.
5. **Does the model find the bugs already fixed?** Not checked. *Recommendation:* make it phase 2's gate, as written. Phase 3 makes the same check for BT-6419. If the model cannot be made to fail on the pre-fix commits, it is missing the command that matters and is not done.
6. **What does the sequential property cost under cover, in a node group, on a CI runner?** The evidence has none of the three. *Recommendation:* phase 3's gate measures it; the case count drops below 100 before any budget is raised.
7. **Does `+T` widen the races enough to matter?** Not tried. *Recommendation:* the two nights of phase 3, compared on cases-to-first-failure. Adopt the flag for the nightly run only if it is at least twice as fast.
8. **How large is the nightly run?** 20,000 cases per property is a starting figure from one machine. *Recommendation:* set it after ten nights so that the step takes about five minutes, half its timeout.
9. **May an edit overlap a class process that held the executor's slot when the executor died?** The executor's documentation says it can. *Recommendation:* decide it as a contract question before phase 4 asserts anything about it; layer 1 excludes the sequence until then.
10. **Pinned generation or checked-in sequences on the pull request?** Both are deterministic; the first follows the generator, the second is independent of PropEr's internals. *Decided (2026-12-18):* pinned generation, with the guard test, and the switch to checked-in sequences on the first failure of that guard or the first pull-request failure traced to shifted generation.

## Migration Path

No user-visible behaviour changes and no user code migrates.

Inside the test suite there is one possible migration, in stage 3: if executor layer 2 is fast enough for the pull request, `beamtalk_workspace_edit_interleaving_tests` is replaced by it, its `BT_CORPUS_SEEDS` and `BT_CORPUS_SEED` variables are replaced by `BT_MODEL_CASES` and `BT_MODEL_SEED`, and its line in `scripts/ci/eunit-timeout-allowlist.txt` is removed in the same change. Until then, and otherwise, the corpus stays as it is.

## References
- Related issues: BT-6411 (this ADR), BT-6412 (Concuerror spike, report of 2026-12-18), BT-6414 (the race the spike found), BT-6415 to BT-6418 (Concuerror follow-ups), pull request #6680 (`just concuerror`), BT-6413 (coverage per runtime module), BT-6419 (the `update_class/2` fix, findings 1 and 7), BT-6420 (the bare stop after the unwatch, finding 5), BT-6234, BT-6250, BT-5923 (the bugs in the Context), BT-5957 (the interleaving corpus), BT-5938 (class row atomic writes), BT-6052 and BT-6066 (test hygiene), BT-6071 (ADR 0159 epic), BT-6232 (runtime complexity audit)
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
