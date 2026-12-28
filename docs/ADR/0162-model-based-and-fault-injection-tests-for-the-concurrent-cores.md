# ADR 0162: Model-Based and Fault-Injection Tests for the Runtime's Concurrent Cores

## Status
Implemented (2026-12-26). Accepted 2026-12-18.

What is there ([Implementation Tracking](#implementation-tracking)): stages 1 and 2 as designed; stage 3 was replaced by a smaller one, [decision 2d](#2d-amendment-real-edits-instead-of-executor-layer-2-bt-7208). The measurements in [Evidence](#evidence-a-throwaway-model-of-the-class-registry) come from a throwaway model that is not in the repository; the detail is in a companion file, [ADR 0162 Evidence](0162-model-tests-evidence.md).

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

- **ADR 0159's budgets.** A pull request targets 14 minutes and 78 runner-minutes. An EUnit test has a 1 second budget and a 5 second timeout; a raised timeout needs an allowlist entry. An EUnit module has a 10 second budget. EUnit runs in node groups on Linux and macOS (ADR 0159 decision 3; since BT-6084, 2026-12-23), and the isolation orders already run modules side by side, so a test must not assume it is alone in its node.
- **An EUnit test runs in more places than one.** `test-runtime` on a pull request (`test-runtime-order` too until 2026-12-23), the `alone`, `reverse` and `random` isolation orders and the full OTP window nightly, and `rebar3 eunit` in one node on Windows and under cover. Whatever is added to EUnit runs in all of them.
- **The OTP window.** A pull request runs the BEAM suites on the newest OTP only; the full window (28 and 29 today, `otp-support.toml`) runs nightly. A change to `runtime/rebar.config` runs the full window on that pull request.
- **Dependencies.** `docs/development/architecture-principles.md` asks for a licence compatible with Apache-2.0 or MIT, active maintenance and a stated reason for each dependency. The runtime's only test dependency today is `meck`.
- **The per-class process stays.** ADR 0158 D3 deferred its removal. Nothing here depends on removing it or argues for it.
- **A failing test must be reproducible by the person who gets it.** A test that fails one run in fifty with no way to replay it costs more than it finds.

## Decision

The short form:

1. Stateful model tests are written with PropEr's `proper_statem`, sequential and parallel. PropEr is a test-profile dependency only.
2. Two models, in this order: the class registry, then the edit executor. Each has a stated abstract state, command set and postconditions.
3. Fault injection is a generated command inside those models, not a separate property.
4. The sequential property runs on every pull request, each case generated from its own fixed seed and each kill settled before the next command. The parallel property, the recovery window and the large random runs are nightly.
5. A failure saves its shrunk command sequence as a file, and that file is what is replayed. A counterexample becomes a permanent example test before the fix merges.
6. A model failure is never re-run to green. It is replayed, classified as one of four things, and acted on.
7. Everything outside the two cores is out of scope, by a stated list.
8. PropEr samples long sequences against the real system; Concuerror (BT-6412) enumerates schedules of short protocols against stubs.
9. The work is staged. Stage 1 is the registry model, and its phase 0 runs the throwaway under the real runners before anything else is built. Stage 2 starts when stage 1's sequential property runs on pull requests.

### 1. Tool: PropEr `proper_statem`

`proper_statem` generates a list of symbolic calls from a `command/1` generator, runs them against the real system, checks a postcondition after each, and shrinks a failing list to a short one. `parallel_commands/1` generates a sequential prefix and two concurrent branches; `run_parallel_commands/2` runs the branches in separate processes and passes if some interleaving of the observed results is explained by the model. That is serializability: PropEr records only `{Cmd, Result}` per branch and ignores real-time order, so a history passes even when an operation returned before another was called and only the opposite order explains the answers. A model can opt in to a real-time check (BT-6436, below).

| | |
|---|---|
| Licence | GPL-3.0-or-later, no linking exception. Accepted as a test-only dependency on 2026-12-18; see [Open questions](#open-questions), question 1 |
| Latest release | 1.5.0 on hex.pm, 2025-04-02 (the previous one was 2021-05-18) |
| Maintenance | Active: commits on `master` through 2026-10-27, including "Extend CI to 29.1" and OTP 29 warning fixes in May 2026. Those are after 1.5.0 |
| OTP window | The README states OTP 21.3 to 29.1. 1.5.0 was used on OTP 28 for the evidence below. Phase 0 runs it on OTP 29 |
| Parallel state machines | `parallel_commands/1` and `run_parallel_commands/2` are documented and exported in 1.5.0 |

PropEr is added to the `test` profile of `runtime/rebar.config` with an exact version, next to `meck`. It is never in a release: the test profile is not part of the bundle.

**Properties run from EUnit, not through a plugin.** A property is called from an ordinary `_test_` function, so it runs wherever EUnit runs (since BT-6084, 2026-12-23, ADR 0159 decision 3's node groups for `test-runtime`; one `rebar3 eunit` node when this was written), under the same timeout rule, and is found by the same module discovery. `rebar3_proper` is not adopted: its last release is from 2020, it adds a second runner beside the node-group runner, and ADR 0159 decided against a second runner.

**One shared helper.** A new `beamtalk_test_model` module is the only place that calls PropEr. It cannot sit in `beamtalk_test_support/src` with the other helpers: that directory is compiled in the default profile and checked by dialyzer, and PropEr exists only in the `test` profile. It goes in `beamtalk_test_support/test/`, which already holds a non-test helper (`beamtalk_test_support_dummy_server`), is compiled only for tests, is not dialyzed, and is on the isolation runner's code path. Phase 1's gate includes `just build` and `just dialyzer` passing unchanged. It sets the case count, holds the pull-request seeds, prints the nightly seed, bounds shrinking and saves a counterexample. Its replay function is added when the first nightly counterexample needs replaying (decision 5). If the interleaving corpus is later replaced (stage 3), its seed plumbing moves there, so there is one seed convention and not two.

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

%% 100 sequential cases, each from its own seed (decision 4). check/2 skips it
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
| `define(Name, Sels)` | `beamtalk_class_registrar:register/2`, as a module's load and `ClassBuilder` do (until ADR 0167 §1: `beamtalk_object_class:start/2`, then `update_class/2` on `already_started`) | the class exists with `Sels` | answers `ok` |
| `redefine(Name, Sels)` | `beamtalk_object_class:update_class/2` | `Sels` if the class exists | `ok`, or not found exactly when the model has no such class |
| `remove(Name)` | the class removal's own order: `beamtalk_class_monitor:unwatch/1`, then a stop of the class process | the class is gone | answers `ok` |
| `kill(Name)` | `exit(Pid, kill)`, then wait for the `'DOWN'` and nothing else | a class with a module is restarted from it and loses its runtime redefinitions; a class without a module is removed (BT-4646) | none: two killers may both find the process alive |
| `lookup(Name)` | `beamtalk_class_registry:ensure_class/1` | none | a pid exactly when the class exists |
| `methods(Name)` | `ensure_class/1`, then `beamtalk_object_class:methods/1` | none | the model's selectors |
| `responds(Name, Sel)` | `ensure_class/1`, then `beamtalk_object_class:has_method/2` | none | `Sel` is one of the model's selectors |

**The monitor is a third actor.** `beamtalk_class_monitor` restarts a killed class on its own, and it is not a command. The model treats a kill and the restart as one step. That is sound only for callers that resolve the class by name through the recovering resolver, because they either see the old process or wait for the new one. So a reader or writer command is one step only when its entry point takes the class name and resolves it itself. A call that takes a class object or a pid reads the row by that pid, and is modelled as two commands, resolve and then use, with a kill allowed between them. Finding 6 of the [Evidence](0162-model-tests-evidence.md#what-it-found) is what counting those two as one looks like.

**The invariant** is the issue's "every reader sees one consistent row", made checkable: every answer of a reader equals what the model says at some point between the reader's call and its return. In the sequential property that is one point. In the parallel property it is PropEr's check, which is serializability, plus, for a model that opts in with `real_time_order/0` (the class registry model does), a real-time check (BT-6436): each parallel command records a monotonic call time and return time, and the property rejects a history unless some interleaving explains it and puts no operation after one that had not yet been called when it returned. Per class and per node that is a sound, incomplete approximation of linearizability: the recorded times are wider than the true interval, so the check can miss a violation and cannot invent one. Without the opt-in it is serializability, which is weaker than the contract in `testing-strategy.md`. The failure is `no_real_time_order` when only the real-time order is violated, and `no_possible_interleaving` when no order explains the answers. The saved counterexample then carries the timestamps (`{real_time, [{Var, Branch, CallNs, ReturnNs}]}`). One operation is judged at two instants, not one: a rename, during which a reader may find the class under both names and never under neither (BT-7073). Both instants lie between its call and its return, so the old name must be gone once it has answered.

**When a removal takes effect.** A removal takes effect when it drops the class's row, not when it begins (BT-6499). A reader that overlaps a removal answers from the row while the row is there, and once one reader has answered the class gone, no later reader answers it present. Every reflection read through a class object makes that judgement in one place, `present_or_gone/3` in `beamtalk_behaviour_intrinsics` (BT-6513), so the readers of one class object agree during a removal. A side with no selectors (often the class side) is judged like any other: the teardown drops the whole row in one step and never leaves an emptied one, so the class side and the instance side of one class object agree (BT-6517; `held_class_side_and_instance_side_agree_during_a_removal_test_` checks it, since the model reads the instance side only). A removal that raises after its mark, without dropping the row, removed nothing: a read that overlapped it answers the class (BT-6518; the removal records its row's drop, `beamtalk_class_removal:row_dropped/1`, and `removed_since/2` counts only such a removal).

**What the first implementation changes from the throwaway.** The readers become the reflection entry points of `beamtalk_behaviour_intrinsics` that BT-6234 was about (`methods`, `selectors`, `includesSelector:`, `respondsTo:`, `>>`), each with the same postcondition; this is part of the first version and not an extension. Most of them take a class object and read by pid (`classMethods/1` does); only the `...FromName` functions take a name. So each is modelled by the rule above: one command where the runtime resolves the name, two where the caller holds the class object. A killed class with a real backing module comes back with that module's compiled selectors, not with none: the empty list in the code below is right only for the throwaway's stub modules. Later additions, each a command: a superclass edge (inherited selectors, `canUnderstand:`), class-side methods, rename. The restart limit is a model extension: the `down` state, amended in decision 2a.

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

The executor is modelled in two layers, because an edit that compiles costs about 100 ms (ADR 0157's gate measured a p99 of 124 to 184 ms for one edit) and the queue's rules do not need a compile to be tested. What follows is the outline. Each layer's state, commands and postconditions are settled by amendment to this ADR when stage 2 starts; neither layer was built for this ADR, and their cost is question 3.

**Layer 1: the queue.** `run/2` takes any fun, so the edit is a stub that records that it ran, in an ETS table the test owns. The state is the edits that must have run, in order, the ones that must not, and whether one is in progress. The commands are submits with each wait mode (`infinity`, `no_wait`, `{deadline, Ms}`), a nested submit, a submit from a class process, `queued()`, and kills of the submitter and of the executor. The invariant is that job edits never overlap and run in submission order, an edit whose submitter died before it started never runs, one that started finishes, and the queue always drains. Kills of the job and interrupts belong to layer 2, because a stub writes no commit claim and no journal marker. Before the model asserts, the executor's two-second restart gap becomes a short wait passed in as an argument or application variable, and question 9 decides whether an edit may overlap a class process that held the slot. Decision 2c settles this layer; the submit from a class process became one from a constructor owner.

**Layer 2: the image and the stored source.** *Not built; decision 2d says what is there instead.* Real edits through the compiler. The state is, for each class of a small pool, the selectors it should have. The commands are saving and removing a method, loading a file, installing a protocol, renaming and removing a class, registering through `ClassBuilder`, and interrupting before and after the job's commit claim. The invariant, checked after every command at quiescence, is that a selector is live in the image exactly when it is in the stored source, both equal the model's set, and the ChangeLog has one entry per edit that landed. Job kills are enumerated, not sampled: a table-driven test kills the job at each of the journal's six markers for each kind of edit and checks the invariant after recovery. Layer 2 covers the property of `beamtalk_workspace_edit_interleaving_tests`, which runs on every pull request today. That corpus is kept, sharing its scenario code with layer 2 through one module, until layer 2 runs on the pull request; it is then deleted with its timeout allowlist line. If layer 2 is too slow for the pull request, the corpus stays as the pull-request guard and layer 2 is its nightly form.

### 2a. Amendment: the restart limit, a third state (BT-6442)

The first version treated every kill as a restart from the module, or as a removal, and left the restart limit out "because it depends on a time window". Past the limit a class is in a third state, and its answers are not those of a class that is not there.

**State.** `down`: the set of classes that have a row and no process because `beamtalk_class_restart_limit` is spent. The model also counts the restarts of each class (`kills`). A class that is down stays down until the case ends.

**Command.** `exhaust(Name)` for a class that is backed by a module and has used none of its budget. It kills the class, waits for each restart, and kills again until a kill is not restarted. Because every kill is waited for, the model knows exactly where the limit is, in both forms of `kill/1`. `recover(Name)` is a new reader: `beamtalk_class_registry:recover_class/1`, which answers the reason.

**Postconditions.**

| Call | Class exists | Class is down | No such class |
|---|---|---|---|
| `recover/1` | `ok` | `down` (the restart-limit error) | `not_registered` |
| `lookup/1`, `resolve/1` | a pid, or a class object | `undefined` | `undefined` |
| `responds/2`, `method_at/2`, the held readers, `send/3` | the class's answer | the restart-limit error (BT-6490), also when a walk up the superclass chain reaches the class | `false`, `not_found`, `class_not_found` |
| `redefine/2` | `ok` | `down` (`class_unavailable` with the restart-limit reason, as `update_class/2` documents) | `not_found` |
| `kill/1` | a restart, or down at the limit | no effect | no effect |

A down class exists but is unavailable (BT-6490, superseding BT-6442's "answers like a class that is not there"). Only the name resolvers (`lookup/1`, `resolve/1`) answer `undefined`, which `ensure_class/1` documents; every read or send that reaches a down class, including through a superclass chain, raises the restart-limit error (`beamtalk_class_restart_limit:limit_error/1`), and a send up the chain never runs a down superclass's compiled method. The model asks `recover/1` for the difference between down and gone. `define` and `remove` of a down class are not generated: what a define answers is undecided (BT-6471), and a remove leaves the restart history behind (BT-6470, a bug). Both commands check for a down class under the lock `exhaust` holds and do nothing, so the check and the command are one step, and the model says they change nothing. BT-6467 settled the overlap with `kill`: a lookup during a kill's restart answers the restarted class, or `down` at the limit, through the same `recover/1` answer, and the model no longer excludes it.

**A send that meets a kill (BT-6472, BT-6495).** The send retries once on the restarted class, so a class method bound to the class process may run twice; this is the accepted cost of not surfacing a raw exit, and is listed in `known-limitations.md`. The retry takes no memo verdict: it is the via-process route, which runs any class method correctly. When the retry cannot reach a process for a class that still exists (`in_class_process`, `unregistered_alive`, or a class killed as fast as it restarts) the send raises `class_unavailable` with that reason, never `class_not_found`; `ensure_available/1` inside a class process raises the restart-limit error for a down class.

**The window.** The limit is 3 restarts in 30 s and is read from the `class_restart_limit` application variable on every check (`beamtalk_class_restart_limit:limit/0`), so a test shrinks the window with `beamtalk_test_boot:with_app_env/4` and no hook in the runtime (ADR 0159, decision 4). The generated cases are shorter than the default window, so the model does not expire a limit. One deterministic test does: it shrinks the window, exhausts the limit, checks the three answers, and waits until `recover/1` answers `ok`. `beamtalk_class_monitor` keeps no budget of its own (BT-6481): it gives up exactly when the registry's check answers the restart-limit error, so the shrunk window reaches every restart path at once.

**Mutation check.** Resetting a class's restart count on every `record/1` makes `exhaust/1` fail with `not_down` in the sequential and the parallel property.

**Superseded (2026-12-23, BT-6714):** a class exists exactly when it has a row. No read or send reaches a down class, waits for a restart or a rename, or raises the restart-limit error, so the model has no `down` state, no `recover/1` and no `exhaust/1`. Since the class process is gone (2026-12-24), it has no `kill` of one either.

### 2b. Amendment: the registrar and the constructor owners (BT-6711)

**Superseded in part (2026-12-27, BT-7200): there are no constructor owners.** `construct(Name)` checks that the constructor ran in the process that sent it, and `kill_owner` and `read_made` are gone. So is the executor model's `construct(Id)` of decision 2c: an edit that a constructor makes is a `nested` one.

ADR 0167 made one process, `beamtalk_class_registrar`, the writer of every class, and moved constructors that may create something into a process per class (`beamtalk_constructor_owner`). The registry model covers both, as the safety net for the removal of the per-class process (ADR 0167 stage 2). 

| Command | Runtime call | Effect on the model | Postcondition |
|---|---|---|---|
| `row(Name)` | `beamtalk_class_metadata:snapshot/1`, nothing resolved or restarted | none | the model's selectors in every column; a row whose columns come from two writes (`torn`) always fails |
| `set_doc(Name)` | `beamtalk_class_registrar:set_doc/2` | the doc is an edited one | `ok`, or not found |
| `kill_registrar()` | kills the registrar, whatever it is doing | none | none |
| `define_interrupted(Name, Sels, When)`, `rename_interrupted(Old, New, When)` | the write, with the registrar killed right before or right after the new row | the write's effect, or none | `registrar_down` |
| `construct(Name)` | a constructor that makes an ETS table, by the normal dispatch path | the class holds the table | made in a constructor owner, or not found, or the owner was killed |
| `kill_owner(Name)` | kills the class's constructor owner | none | none |
| `read_made(Made)` | a read of that table | none | there with its content while the class exists, also under a new name; gone once the class is removed |

There is no batch command: `register_batch/1` was measured and not built (ADR 0167 §1).

A write that answers `registrar_down` is one the caller makes again. The model does so only when the write has not taken effect, so an answer of `registrar_down` for a write that took effect twice, or half, fails. After each case every class is removed, and nothing of the pool may be left: no process, no rename record, no constructor owner, no table.

The rule for what the model finds here: a race that ordinary defining, renaming, removing and sending can reach is fixed. A window that needs a process killed at an exact instant is noted in the model at the line that steps around it, citing BT-6711, and fixed only when that takes a few lines.

### 2c. Amendment: executor layer 1, the queue (BT-7198)

This settles the details that decision 2 left open. The model is `beamtalk_workspace_edit_executor_model_tests`. An edit is a stub that records that it runs and then holds until a command tells it to finish, so the model decides when the queue may move.

**State.** Whether the executor is up; the edits that run, oldest first (one, and those that its constructors made); the edits that wait, in order; and for each running edit what its submitter will be told, if the submitter or the executor was killed meanwhile.

| Command | What it does | Effect on the model | Postcondition |
|---|---|---|---|
| `submit(Id, Wait)` | `run/2` from a process of its own, with `infinity`, `no_wait`, a deadline that never passes in a case, or one of 1 ms | the edit runs if nothing does, else it waits; none if it is refused | accepted; "busy" only for `no_wait` or the short deadline, and only while an edit runs or waits; "queue stopped" exactly when the executor is down |
| `construct(Id)` | an edit submitted as a constructor owner does that runs a constructor for the running edit | it runs beside that edit | started at once |
| `nested(Wait)` | the running edit submits one | none | it ran inline, in the same job, also with the executor down |
| `finish(oldest or newest)` | that edit ends | the next waiting edit starts once none runs | the submitter got the value; or "queue stopped" if the executor was killed meanwhile |
| `queued()` | `queued/0` | none | the submitters that wait, in order |
| `kill_submitter(Id)` | kills it | a waiting edit is dropped, a running one goes on | none |
| `kill_executor()`, `restart_executor()` | kills it; starts it, as its supervisor would | the queue is empty, what runs goes on; edits are accepted again | none |

In a sequential case every answer also carries what runs and what waits at that moment, which must equal the model. After each case the executor is started if it is down, every edit finishes, and an audit of the whole case checks: each edit ran as often as its answer says (once, or not at all if it was refused), no two edits overlapped except an edit and those of its constructors, of two edits where one was accepted before the other was submitted the first started first, and no row of `interrupt/1` is left.

**Kills.** A kill is a command that returns at the `'DOWN'` (decision 3). Every other command first waits until the edits that have started hold and none can start, because an edit starts in processes of its own and nobody is told when. In the parallel property a kill lands at any point of the other branch's commands. The executor has no supervisor in the model, so that the time without one is a state and not a race. The gap that `run/2` waits for a restarted executor is the application variable `edit_executor_restart_wait_ms`, 2 s by default and 2 ms in the model.

**Limits.**

- The job, its wrapper and the interrupts are not killed or sent here. A stub writes no journal entry, so their recovery is tested with real edits (decision 2d).
- The model does not say which of two edits submitted at the same time goes first.
- An edit that the executor had just taken from the queue when it was killed may not run, although nothing refused it: its submitter gets the error that does not say which. The model allows that at the kill only.
- An edit is over a moment after its submitter has the answer, so `no_wait` submitted at once after another edit may still be refused. `run/2` documents it, and the model waits it out.
- If a submitter and the executor are killed together, or a submitter before it has handed over its edit, the interrupt row of the dead submitter stays. It has no effect (`track_caller/1` documents it), and the audit allows it for such a case only.

**What it found.** All four concern an executor that is killed.

1. The submitter was told that the edit "was killed, most likely for needing more than the 512 MB of memory". It is now told that the queue stopped. Found in the shortest possible case: submit, kill.
2. The row described under Limits: noted, not fixed.
3. An executor killed after it started an edit, and before it told the submitter, made `run/2` answer the refusal that promises that nothing ran. It now raises the error that promises nothing. Seen while the model was written; the model finds it when the moment is held open for 1 ms.
4. An executor killed between the start of an edit's wrapper and that of its job let the next executor miss the job, so two edits could overlap. The job supervisor now starts no job for a dead executor, which closes the window. Seen and checked in the same way.

Findings 1, 3 and 4 have an example test in `beamtalk_workspace_edit_executor_tests`.

**Where it runs, and its cost.** In the nightly only: it does not export `pull_request_enabled/0`. That departs from decision 9's rule for stage 2, by the owner's wish to add nothing to pull requests. A case takes 25 ms (sequential) or 30 ms (parallel) of processor time, about five times one of the registry model, because every edit starts four processes and every command waits for them. `soak_divisor/0` is 5, so a night runs 4,000 cases per property, in about 4 minutes of one of the job's four nodes.

**The start condition was not met as written.** Stage 1's sequential property has been on pull requests since 2026-12-20, but the ten green nights before that did not happen: of the nights from 2026-12-19 to 2026-12-25, the 19th, 21st and 22nd were red. The owner decided on 2026-12-26 to start stage 2.

### 2d. Amendment: real edits, instead of executor layer 2 (BT-7208)

Stage 3 was to be a PropEr model of real edits. The owner decided on 2026-12-26 not to build it. An edit that compiles takes about 100 ms, so a night would run a few hundred cases, which is too few for PropEr to add much over the corpus that exists: shrinking, for a second model to maintain. The part of layer 2 that finds bugs without luck, the enumerated kills, needs no model. So the two existing tests were extended, for at most 5 runner minutes a night.

**Kills: a table.** `beamtalk_repl_loader_tests` kills the job of every kind of edit at every state the journal can be left in, and checks the image, the stored source and the ChangeLog after the recovery.

| | |
|---|---|
| Kinds of edit | method save, method removal (of a method in the file, and of one that never reached it), file load, reload, inline class, first load and reload of a protocol, rewrite of a class (one class of a rename), save of a new class |
| Steps | before the load; after it; at `loaded`, `activating`, `activated`, `stored` and `logged`; between the store and `stored`; between the ChangeLog entry and `logged` |
| Class removal | a table of its own: it loads nothing, so it has no markers. Its commit is the drop of the class's row. Killed before the drop, after it, before and after the unload's clean-up, and after its ChangeLog entry |

Pairs that cannot occur: a class removal at any marker of the load; and "before marker M" for the other markers, which is the same state as "at the marker before M", because nothing is changed in between. A `ClassBuilder` registration has no entry in the journal: it is one insert of a row, done or not.

**Class removal is journaled now.** It was not, and it was not the only gap. The work on these tests found the following, each fixed with this amendment and held by a test that failed before:

1. A class removal killed after the class was gone left its stored source, its loaded module, and no ChangeLog entry.
2. An interrupted class removal answered "cancelled", and the class was then removed.
3. A class with a method still running in some process was removed, but its source stayed and the ChangeLog had no entry.
4. A method removal that was interrupted after it landed had no ChangeLog entry, so the next flush left the method in the file.
5. A method removal that was interrupted before it landed left the method's signature on record as removed, and so did one whose job was killed there. So did an edit of a method that a protocol provides, with the new one.
6. A first protocol load that was interrupted or failed left its text as the stored source of a protocol that is not live.
7. Renaming a class made with `ClassBuilder`, undoing that, and registering one, claimed no commit, so an interrupt that came too late answered "cancelled".
8. A class removal that answered "cancelled" could already have stopped the class's actors.
9. A sync that removed a class whose code still ran logged that the removal was refused.
10. A method saved on a protocol had no ChangeLog entry when the caller was interrupted after it landed, so a flush did not write it. Nor had it, or the removal of one, when the job was killed while it checked the method's senders again.

**The corpus.** `beamtalk_workspace_edit_interleaving_tests` gained method removal, class removal and interrupts: once the edit is submitted, while its job runs before the commit claim, and after the claim. Its checks are that an edit whose interrupt answered "cancelled" left nothing, one that answered "committed" landed, what was removed is gone from the image, the source and the code server, and the ChangeLog has the entries of the edits that landed and no others. The scripts are now a pure function of the seed. It stays as it was on pull requests, with 8 scenarios.

**Where it runs, and its cost.** `just test-edits-soak`, a step of the nightly job `models-soak`, runs 100 new scenarios a night and the whole table. The two modules run beside each other: the scenarios take about 1.2 s each, the table's module 40 s, so about 2 minutes on a 4-core machine, and a timeout of 5 minutes on the step. A pull request runs the method save at every step as before, the class removal's table (both cheap), and each other kind at three steps: at `loaded`, before `stored` and before `logged`. The two modules took 35 to 38 s together before and take 34 to 35 s now.

**Not covered.** An edit of several classes (the rename of a class with references, the rename of a method, a protocol reload that recompiles its users) has a journal entry per class and none for the whole. A job killed between two classes leaves some of them rewritten. Each class agrees with its source, but the edit is half done and has no ChangeLog entry. An interrupt cannot do this, since the job goes on; a kill can, and in use that takes an edit over the job's 5 minutes or 512 MB. A journal entry for the whole edit would close it and is a design of its own. The undo of an added method has a like window: a job killed after the method is removed and before its ChangeLog entries are retired leaves them pending, so a flush would write the method. Undoing it again finishes the job.

### 3. Fault injection: a generated command, in the same model

"Kill a process at a random step" is a command the generator picks like any other, with its own weight (about one command in ten in the throwaway). It is not a separate property. The reason is in the evidence: the first real finding was a kill followed by an ordinary write, and a separate fault property would need its own copy of the model to say what a write should answer after a kill.

Two rules make the fault usable.

- **The fault is complete when the process is dead, not when the system has recovered.** This is the nightly form; the pull-request form waits for the restart to settle (decision 4). The command waits for the `'DOWN'` and returns (`beamtalk_test_proc:kill_and_wait/1`). The commands that follow run inside the recovery window. Without the wait for the `'DOWN'`, the model cannot say whether a following read came before or after the kill; with a wait for recovery, the window that BT-6250 was about is never tested.
- **The model says what a kill does to the state.** For the registry: a restart from the module, or a removal. For the executor: nothing for a kill of the submitter after the edit started, a dropped edit before, and a roll-forward for a kill of the job.

Which process a kill command may target is fixed per model: the registrar for the registry (decision 2b); the submitter, the install job and the executor for the executor model. `beamtalk_class_monitor`, `beamtalk_class_sup` and the ETS heir are not targets in the first version.

**The 206 hand-written kills.** The models make none of them redundant on the day they land. A kill test is a candidate only where it kills a process the model also kills: 23 sites in the registry's test modules (`beamtalk_class_registry_tests`, `beamtalk_class_in_caller_tests`, `beamtalk_class_instantiation_tests`, `beamtalk_behaviour_intrinsics_tests`), once the registry model has the readers and the later commands of decision 2, and the executor and submitter kills among 12 sites in the executor's (`beamtalk_workspace_edit_executor_tests`, `beamtalk_workspace_install_job_tests`, `beamtalk_repl_loader_tests`). The tests there that kill at a named point stay: they are deterministic at a point the generator only reaches by chance. The other 171 (supervisors, actors, announcements, IO capture, tracing, sessions, the WebSocket handler and the rest) are out of scope (decision 7). So at most about 35 of 206 are candidates. The 206 count only literal `exit(Pid, kill)`; the same rule applies to the 90 call sites that kill through `kill_and_wait`. A candidate is deleted only when the pull request that deletes it shows two things: the model generates its sequence, and the model fails when the fix the test guards is reverted. Otherwise it stays. The count is a ceiling, not a target.

*Amended (2026-12-26):* the review of these candidates is dropped as planned work. The tests are cheap, and proving one redundant costs more than running it. The rule stays for whoever wants to delete one.

### 4. Where it runs, and for how long

| | Pull request and push to `main` | Nightly |
|---|---|---|
| What | The **sequential** property of each model that is green (decision 9) | The sequential and the **parallel** property of every model |
| Where | Inside EUnit, as an ordinary test | The same test modules, run by `eunit-isolation.escript` with `BT_MODEL_CASES` set, as a job in `nightly.yml` beside `eunit-isolation`, on the newest OTP of the window |
| Cases | 100 | 20,000 per property to start; set from the first ten nights |
| Generation | Fixed: case i from its own seed | Random; the seed is printed first |
| Purpose | The model still compiles and still matches the runtime's contract on the same sequences as yesterday (a new command or weight changes what each seed generates; a change to one case shifts no other) | Find new sequences and new schedules |
| On failure | Fails the pull request | Fails the nightly job and prints the counterexample term in the log; `ci-triage.yml` files the issue from the log. It does not replay: the person who picks the issue up does (decision 6) |

**Why only the sequential property on a pull request.** A pull request should fail for what it changed. A sequential property with fixed generation is close to a deterministic test, with one exception that the evidence itself shows: after a kill, `beamtalk_class_monitor` restarts the class from its own process while the test's next command runs, and [finding 1](0162-model-tests-evidence.md#what-it-found) was found by a sequential run for that reason. So the kill command has two forms. On a pull request it waits, with `beamtalk_test_wait`, until the class is a live process again or its row is gone, and only then returns; the sequence is then one process talking to a settled system. In the nightly run it returns at the `'DOWN'` (decision 3), and the commands after it run inside the recovery window. A parallel property is not deterministic, whatever the seed: its schedule is the machine's, and an EUnit test runs several times per pull request and again in every nightly order and on every OTP (see Constraints). A parallel failure on an unrelated pull request would leave its author with a red run and, under decision 6, no permitted re-run. So the parallel property never runs on a pull request. The cost is stated plainly: the pull request no longer tests the recovery window at all, and finding 1 would have been a nightly finding, not a pull-request one.

**How generation is fixed.** Case i of the pull-request run is generated from its own seed with `proper_gen:pick/3` (type, size and seed) and run with `proper_statem:run_commands/2`. The seeds are a fixed list in `beamtalk_test_model`. `pick/3` is documented by PropEr, though described there as for demonstration. This replaces seeding `rand` before `proper:quickcheck/2`, which has no seed option in 1.5.0 and is pinned that way only by undocumented behaviour. And a case does not depend on the cases before it, so a change to one case's generation does not shift every later case. `beamtalk_test_model` has a guard test that two runs with the same seeds generate the same command lists, so a PropEr release that changes `pick/3` fails that test and not a model. A pull-request failure is shrunk with PropEr's shrinker on the failing case, bounded as below. The fallback, if the guard fails and cannot be fixed, is a checked-in file of generated command lists, run with the same `run_commands/2`.

**The budget.** The registry throwaway took 0.11 to 0.17 seconds per 100 sequential cases. That would fit the 1 second per-test budget with no timeout allowlist entry, but it excludes the per-case reset, the per-case `quietly/1` and the settled kill (which waits through `beamtalk_test_wait`'s 5 ms polls), and it was measured without cover and outside EUnit. Phase 0 measures the real figure, and phase 3's gate checks it on a CI runner. A property that cannot run 100 sequential cases in a second there runs fewer or runs nightly only. No budget of ADR 0159 is raised.

**Shrinking is bounded on the pull request.** A failing property that is still shrinking when EUnit's 5 second timeout fires prints nothing. On a pull request the helper writes the unshrunk failing case before shrinking starts and passes `{max_shrinks, N}` with a small N. Full shrinking happens in the nightly run or locally, from the saved case.

**The nightly run is not a second runner.** It is the model test modules, run one per fresh node by the script that already does that, with `BT_MODEL_CASES` and optionally `BT_MODEL_SEED` in the environment. Each model module carries one raised EUnit timeout for that mode, with its line in `scripts/ci/eunit-timeout-allowlist.txt`. It is a `nightly.yml` job that calls a `.github/actions/beam-suite-*` action and a `just test-models-soak` recipe. It has no row in `scripts/ci/ci-table.toml`, which holds one row per `ci.yml` job. The soak step has its own timeout, set in phase 1 from the case count (question 8), separate from the job's, because a nightly job builds for itself first. At the measured rate, 20,000 parallel cases of the registry model take about a minute.

### 5. Reproducing a failure

**The unit of reproduction is the counterexample, not the seed.** A seed regenerates the same sequences only with the same case count, because PropEr's size schedule depends on it, and a re-run executes every earlier case again. For a parallel failure even the same commands run under a new schedule. So every failure is saved as a file holding the command sequence (shrunk, or unshrunk where shrinking was cut short), the seed and the case count, in `file:consult/1` form, and that file is what is replayed.

**What the failure prints.** The format is proposed; the counterexample shown is the parallel form of [finding 1](0162-model-tests-evidence.md#what-it-found):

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

The nightly job prints the term in its log, where `ci-triage.yml` can read it (that workflow reads logs and cannot download artifacts), and also uploads the file. The replay tooling, `beamtalk_test_model:replay/3` (run one saved case N times and report how many failed) and `just test-models-replay`, is built when the first nightly counterexample needs replaying, and not before; the last line of the format arrives with it. A sequential case in the settled form fails every time or is not a counterexample; one with a kill in the nightly form may not, and is replayed like a parallel one. In the throwaway, a shrunk parallel counterexample failed 497 of 500 replays.

**From counterexample to permanent test.** Before the fix merges, the counterexample becomes an example test in the core's own `_tests` module:

- A sequential counterexample is written out as the plain calls it shrank to: three commands for finding 1.
- A parallel counterexample is written as a deterministic test that forces the interleaving, by parking a process at a named point the way `t_kill_mid_install_consistent` does, or with `beamtalk_test_wait:sync/1`. A replay loop is not a regression test: it passes sometimes on broken code.
- The fix's pull request shows the example test failing before the fix. This is the rule the repository already applies to a state-threading fix.

The pull-request seeds are not changed to make room for a fix.

### 6. Flakiness policy

A model test that fails one run in fifty is one of four things. Which one is decided by replay and by the written contract, and never by re-running the job until it is green.

1. **Replay** the saved counterexample 200 times on the commit that failed. Triage in CI does not do this (`ci-triage.yml` is triage only, with no reproduction); the replay and the classification are done by whoever takes the issue it files, with `just test-models-replay` (built for the first such issue, decision 5).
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
| The expiry of the class restart limit's window | The model's cases are shorter than the window; a clock would be a hook | `down_ends_when_the_window_passes_test_/0`, with the window shrunk through the application variable. The limit itself is modelled (decision 2a) |

BT-6413 (coverage per runtime module, a companion issue of this ADR) reports line coverage for every runtime module, in and out of this list. It is a measurement and not a gate, and it says where example tests are thin; it does not widen the scope of the models.

A third model is a new decision, made by amendment to this ADR with the same three things: state, commands, postconditions.

### 8. Relationship to Concuerror

This ADR has two companion issues, filed with it: BT-6412, the Concuerror spike on three small protocols, and BT-6413, the coverage report per runtime module (decision 7). The spike, with a gate of about ten minutes of exploration and about 100 lines of stubs per target, reported on 2026-12-18. The job interrupt racing a job that finishes by itself ran in about 3 seconds with 50 lines of scaffolding and found a real ordering bug (BT-6414, fixed in #6679); its test is merged behind `just concuerror`, under `runtime/concuerror/` and off the pull-request path (#6680). An actor's call with a timeout and the install journal's write, kill and recover both failed the stub gate, and the spike recommends Concuerror as a local tool for small message protocols, with four more filed as BT-6415 to BT-6418; BT-6412 has the details.

The two tools answer different questions.

| | PropEr state machines (this ADR) | Concuerror (BT-6412) |
|---|---|---|
| Input | Generated sequences of 1 to about 40 commands | One short test, written by hand |
| Schedules | Whatever the scheduler does, sampled many times | Every interleaving, up to a preemption bound |
| System | The real one: ETS, the code server, the class supervisor, the compiler port | A few instrumented processes; NIFs cannot be instrumented, timeouts are not timed |
| Finds | Wrong answers after unusual sequences, and races wide enough to hit by sampling | Races of any width in a small protocol, with the exact interleaving |
| Says "no bug" | Never | Yes, for that test and that bound |

**The division.** The models own the two cores end to end. Concuerror owns message protocols of at most four processes that can be isolated with few stubs, which the spike showed means protocols whose processes mostly talk to each other: the job interrupt and the BT-6415 to BT-6418 list. The spike's result moves one thing onto the models. The install journal failed the gate, so nothing checks its write, kill and recover rule exhaustively; executor layer 2's enumerated job kills (a kill at each of the six markers, for each kind of edit) and the two existing kill-point tests are its coverage. That makes the enumerated kills part of layer 2's first version, not an extension. (They were built without layer 2: decision 2d.)

**The hand-off.** *(A rule for such a counterexample when there is one; no work is planned for it since 2026-12-26.)* A parallel counterexample that replays rarely (under 1 in 20) and involves at most four processes, no port and no call into the class registry or the compiler is a candidate Concuerror test: PropEr found that a race exists, and Concuerror can give the interleaving. The spike's experience is that most registry races will not qualify, because a class process calls into ETS, the code server and the class supervisor. A Concuerror finding becomes an example test under decision 5, the same as a PropEr one.

Concuerror is a local tool built from a pinned commit (the spike's ran on OTP 28.5), not a rebar dependency, and this ADR does not depend on it.

### 9. Staging

The evidence supports the registry model. The rest waits until that model runs on pull requests, which shows that a model fits the runners and the budgets.

| Stage | What | Starts when |
|---|---|---|
| **1** | Phase 0 runs the throwaway under the real runners. Then PropEr and `beamtalk_test_model`, and the registry model: both properties nightly from the day it lands, green, on a `main` that has BT-6419; the sequential property on the pull request once the nightly run, both properties, has been green for ten nights | Acceptance |
| **2** | Executor layer 1, nightly; on the pull request (sequential) by the same rule. Its details are settled by amendment when it starts (decision 2) | Stage 1's sequential property runs on pull requests |
| **3** | *Replaced on 2026-12-26 by decision 2d:* the enumerated job kills and a larger interleaving corpus, without a model. The kill-test review of decision 3 and the Concuerror hand-off of decision 8 are no longer planned work | The owner's decision |

A model never sits red on the nightly. The registry model as the throwaway had it fails on `main`, on finding 1. The fix is BT-6419, an issue of its own with its own example tests, and it lands before the model. So the model lands green on a `main` that has BT-6419, and phase 2 confirms that it fails on BT-6419's parent commit. If the nightly run has found nothing in 30 nights, that is noted on the epic; it does not hold stage 2.

## Evidence: a throwaway model of the class registry

One model was built before this ADR was written, to learn what such a model costs and finds. It is the registry model of decision 2 with three class names and three selectors, on PropEr 1.5.0, OTP 28 and the runtime at `8e555fa`, in one `erl` node with its own class monitor, the restart limit lifted and the logger silenced. The code is not in the repository. The setup, the timings, each failure and what the run did not show are in the companion file, [ADR 0162 Evidence](0162-model-tests-evidence.md).

- **Size.** A 290-line model module (about 70 lines of model, 115 of wrappers, 60 of fixture, 30 of properties), two 15-line stub modules, no mocks and no production change.
- **Time.** 0.11 to 0.17 s per 100 sequential cases, and 0.24 to 0.45 s per 100 parallel cases. Neither includes the per-case reset that decision 2's fixture rules require, cover, EUnit or a CI runner; phase 0 measures the real figure.
- **Failures.** Seven. Two were one runtime finding, `update_class/2` racing a crash (findings 1 and 7, BT-6419). Five were the model or the contract (findings 2 to 6: three model bugs, two contract gaps). Finding 5 also left a narrower case on the runtime's real removal path, not reproduced (BT-6420).
- **Shrinking** took a sequential case from 27 commands to 3. Narrow races are slow to sample: finding 7's sequence appeared once in about 3,000 parallel cases, and then failed 497 of 500 replays.
- **Not shown.** It was not run on the commits before the BT-6250 and BT-6234 fixes, did not drive the reflection readers, and never fixed generation. No executor model was built.

## Prior Art

**QuickCheck state machines and PULSE (Erlang).** The technique is Quviq QuickCheck's `eqc_statem`. Claessen and others, "Finding Race Conditions in Erlang with QuickCheck and PULSE" (ICFP 2009), added parallel command sequences checked for linearizability and a user-level scheduler, PULSE, to make schedules repeatable. Hughes and Bolinder, "Testing a Database for Race Conditions with QuickCheck" (Erlang Workshop 2011), found five races in `dets` this way, in code that had been in production for over a decade. Quviq QuickCheck is commercial and PULSE is part of it. Adopted: the method. Not adopted: the product.

**PropEr.** The open implementation of the same interface, including `parallel_commands`. It has no controlled scheduler, so a parallel failure is sampled, not replayed; decisions 5 and 6 are built around that. RabbitMQ's `ra` and `khepri` (both Apache-2.0 and MPL-2.0) carry PropEr in their test profiles. Apache CouchDB removed it over the licence. Erlang/OTP's Common Test ships `ct_property_test`, which runs a property under QuickCheck, PropEr or Triq, whichever is installed. Triq is Apache-2.0, which would settle the licence question, but its last release is 1.3.0 from 2018. Triq is not adopted: the repository's dependency rule excludes unmaintained packages, and a parallel state-machine runner could not be confirmed.

**Elsewhere.** Elixir's `StreamData` (Apache-2.0, maintained) has generators and shrinking and no state machines, and `PropCheck` wraps PropEr and inherits its licence. PonyCheck and Gleam's `qcheck` are property libraries without state machines. Akka's multi-node testkit injects faults (throttle, blackhole, disconnect) between nodes from a hand-written script; the fault here is a process kill inside one node. Pharo and Squeak have no maintained property-based or model-based testing library that was found; SUnit example tests are the practice, and BUnit follows SUnit. Nothing to adopt from any of them, and this ADR adds nothing at the Beamtalk language level.

**Concuerror.** Stateless model checking of Erlang programs (BSD-2-Clause). Tried in this repository by BT-6412; see decision 8.

**Deterministic simulation.** FoundationDB wrote its simulator before its database, and Antithesis runs a whole system under a deterministic hypervisor. Both make every failure replayable, which sampling cannot. The BEAM has no deterministic scheduler: `erl +T` perturbs timing and `+S 1` reduces parallelism, and neither makes a run repeatable. Not adopted; see Alternatives.

**In this repository.** The Rust corpus tier (`just test-corpus`, the ADR 0111 verifier and the agreement proofs run over generated programs) is the same idea on the compiler: generated programs, an invariant, a slow tier off the pull request by default, and a rule that a fix is proved over the corpus and not over the repro. Decisions 4 and 5 copy its shape.

## User Impact

The usual personas (newcomer, Smalltalk developer, BEAM developer, operator) are users of the language. This ADR changes no syntax, no message and no REPL output. Its effect on them is indirect, and its direct effect is on the people who change the runtime.

- **Newcomer.** Nothing to learn. The effect is fewer "class not found" answers and fewer lost edits in a long REPL session, which a newcomer cannot diagnose and would read as the language being unreliable.
- **Smalltalk developer.** The live image is the thing a Smalltalk developer trusts most and Beamtalk's is spread over processes. The executor model's invariant, the image and the stored source agree after any sequence, is the image-integrity promise stated as a test.
- **Erlang/BEAM developer.** PropEr state machines are the idiom this developer expects for OTP code of this kind, and the models are plain Erlang against public functions. One new thing: a failure is a command sequence and a seed, not a line number.
- **Operator.** No runtime change, no new process, nothing in a release. The effect is on what a crash does: each model writes down what every call answers during a restart, and tests it.
- **A contributor, or an agent session, changing a core.** A change to `beamtalk_object_class`, the registry or the executor can fail a model test with a sequence the author did not think of. The author then replays it, classifies it (decision 6) and either fixes the code or changes the model with a citation. A change to a core's contract now has a second place to update, the model, and that is deliberate.
- **Someone writing a new runtime test.** EUnit stays the default (ADR 0159 decision 6). A model is not where a new example goes. A new command or a new reader on an existing model is.

## Steelman Analysis

The cohorts are the people this ADR affects (see User Impact): a contributor, a BEAM veteran, an operator, the maintainer and, where it has a view, a language designer. The strongest case for each option not taken is given with that option under Alternatives Considered. What is left here is where the arguments pull against each other.

### Tension points

- The strongest objection is the maintainer's: a model is a second statement of the contract, and it is wrong about as often as the runtime in its first days. The answer given here is that the runtime had no first statement for "what does this call answer during a restart", and the model's wrong guesses were how the answer got written down. That holds only if the model stays small. Decision 7's limit and the three-names, three-selectors pool are what keep it small.
- In-house against PropEr is a real choice, and the licence could force it. What PropEr gives that the 571-line corpus does not is shrinking and the parallel check (serializability of the branches; the class registry model adds a real-time check, BT-6436). Shrinking took finding 1 from 27 commands to 3. Both are a few hundred lines each to write and harder than that to get right.
- Concuerror and sampling disagree about narrow races, and Concuerror is right about them. It cannot run the real class registry (ETS tables with an heir, a supervisor, the code server), which is where finding 1 was, and BT-6412 showed the same for the install journal. The two tools found one real bug each on the same day, in different places, which is the division of decision 8 rather than a contest.
- Nightly-only loses one thing: the model rots. A contract change that breaks the model would be found the next morning by someone else. The decision takes the half of this argument that holds: the parallel property is nightly-only, and the deterministic sequential one stays on the pull request to catch the rot.

## Alternatives Considered

**Keep hand-written example tests only.** No new tool; each race gets a test when it is found. Its case: every example test names what it checks and fails at a line, where a model test fails with a term to decode (contributor); the one runtime finding needs a crash in a microsecond window, which OTP survives by restarting (BEAM veteran); nothing here changes what ships, and the 206 kill tests cover the crashes that have happened (operator); five of seven throwaway failures were the model or the contract, a second codebase against a runtime that changes weekly (maintainer). Rejected: the three bugs in the Context were found by reading code and by an OTP version scheduling differently, not by a test, and the throwaway found two more windows in a second of machine time in a core that had just been audited. Example tests cannot find a sequence nobody thought of. The cost objection is answered by scope, not dismissed: two models, not a model per module.

**An in-repository generator and runner.** Extend the pattern of `beamtalk_workspace_edit_interleaving_tests`: scripts as a pure function of a seed, a check at the end. Its case: no GPL question, no third-party release schedule, no OTP 29 uncertainty, and the corpus already does it in 571 lines, as the Rust corpus tier does by hand (maintainer, contributor); a generator that knows Beamtalk classes could also produce Beamtalk programs (language designer). Rejected as the first choice: it has no shrinking and no per-step check, so a failure is "seed 5 disagrees at the end" over twenty operations, and it has no notion of which interleavings are acceptable beyond the end state. Writing those is writing `proper_statem`. It becomes the choice if the answer to question 1 is ever reversed, and decision 1's helper module is where it would go, so that the models do not change.

**Concuerror for the two cores, or Concuerror only.** Its case: it would find finding 7 in the first run of a four-process test, with the interleaving printed, and can say when no race is left; a failing interleaving replays exactly, with no replay rate and no flake policy; and here it found BT-6414 in three seconds with 50 lines of scaffolding (BEAM veteran, contributor). Rejected for these cores, kept for small protocols (decision 8): the registry and the executor rest on ETS tables shared with an heir process, the code server and, for the executor, a port, and Concuerror cannot instrument NIF-backed modules. BT-6412 measured this rather than predicting it: the install journal, the smallest piece of the executor core, failed the spike's 100-line stub gate because its recovery rule calls about eight modules.

**`rebar3_proper` and a separate `prop_*` suite.** The conventional layout: properties in `test/prop_*.erl`, run by `rebar3 proper`. Rejected: a second runner beside the node-group runner, a second module-discovery rule, a plugin last released in 2020, and a separate CI job with its own build. Calling PropEr from EUnit gives the same result inside the run that exists.

**Nightly only, nothing on the pull request.** Its case: a pull request should fail only for what it changed, a fixed run that passes every day says nothing new, and it costs nothing against the 14-minute target (contributor, maintainer). Taken in part: the parallel property is nightly-only. The sequential one stays on the pull request, for the last tension point. The opposite, both properties on the pull request, was in the first draft of this ADR and is rejected for the reason in decision 4: the parallel property is not deterministic under any seed, and it would run several times per pull request.

**A random seed on every pull request.** More sequences explored per day, for free, and no fixed seed list to keep. Rejected: a pull request would fail on a sequence unrelated to its diff, and the person least able to classify the failure would be holding it. The nightly run explores; the pull request guards.

**Checked-in command sequences as the pull-request form.** Generate a set of command lists once, check the file in, and have the pull request run exactly those with `proper_statem:run_commands/2`; regenerate on purpose. It is deterministic by construction, readable in a diff, and does not depend on PropEr's generator at all. Not chosen, and kept as the fallback of decision 4: a checked-in list does not exercise a new command until someone regenerates it, and a regeneration is a large diff nobody reviews. The per-case seed takes away most of its advantage, since it rests on documented functions and a change to one case shifts no other. It becomes the form if the seed guard test fails and cannot be fixed. Question 10 records the choice.

**Fault injection as a separate property.** A "chaos" property that kills random processes while a fixed workload runs, checked only for "the system is still up". Rejected: without the model it cannot say what any answer should be after the kill, which is where every finding of the throwaway was. Kept as a command inside the models.

**Trace-point fault injection (snabbkaffe).** EMQX's `snabbkaffe` checks properties over a trace of events, and can inject a crash or force an order at a named trace point. It is permissively licensed (not re-checked for this ADR), which would avoid question 1, and its injection is deterministic, which sampling is not. Rejected for these cores: the trace points are macros in production code, and ADR 0159 decision 4 rejected test-only hooks in the runtime as a rule. It also does not generate sequences. The idea it shares with the kill-point tests, a fault at a named point, is kept in the enumerated job kills of executor layer 2.

**Controlled or perturbed scheduling.** Run the parallel property under `erl +T 9`, or with `erlang:yield/0` injected at message sends, to widen races; or a PULSE-like scheduler for exact replay. Not rejected, not decided: `+T` on the nightly run is one flag, compared when the first nightly counterexample is replayed (question 7). A controlled scheduler is a project of its own and is what Concuerror already is.

## Consequences

### Positive
- The two cores get tests that explore sequences and schedules nobody wrote down, with a failure shrunk to a few commands.
- Each model is a short, executable statement of what every call answers during a crash and a restart. The runtime has no such statement today, and decision 6 gives an undecided answer a place to be decided.
- For the two cores, where to kill stops being a hand-made choice per test.
- The pull-request addition is deterministic, and each case stands alone: a changed case shifts no other. Its cost is unmeasured until phase 0, which measures it before anything else is built.

### Negative
- A GPL-3.0-or-later test dependency in an Apache-2.0 repository, accepted as a written exception to the dependency rule (question 1). It is not distributed. A contributor or adopter whose own policy forbids any GPL dependency is affected all the same, and the answer for them is the one-module boundary.
- A model is a second place where a contract change must be made, and in its first weeks it is wrong about as often as the runtime.
- A parallel failure cannot be replayed exactly. Triage costs a replay loop and a classification, and some failures will not replay at all. The replay tooling does not exist until the first nightly counterexample needs it; whoever gets that issue builds it first.
- Parallel findings arrive the morning after the change that caused them, for whoever is looking, and not on the pull request that caused them. Narrow races are found slowly: once in thousands of cases for one of the findings.
- Fixed generation uses `proper_gen:pick/3`, which PropEr documents but describes as for demonstration. One guard test watches it, and a change to the generator changes what every seed produces.
- The pull request does not test the recovery window. A race there is found the next morning.
- Whatever joins EUnit runs in every EUnit job: both pull-request runs, three nightly orders, the OTP window, Windows and cover.
- PropEr's last hex release predates OTP 29. If it does not build cleanly there, the dependency is a git ref and not a hex version.
- The executor, which is the core ADR 0157 was written for, gets no model until the registry model runs on pull requests.

### Neutral
- No production code changes, except the executor's restart-gap wait becoming an argument or application variable (decision 2, phase 4; it is hard-coded today as 20 polls of 100 ms). Finding 1 is filed as BT-6419 and fixed before the model lands; the narrow case left by finding 5 is BT-6420.
- No hand-written test is deleted by this ADR. At most about 35 kill tests are candidates, each by its own proof (decision 3). The interleaving corpus stays (decision 2d).
- EUnit stays the default layer for a runtime test. ADR 0159's layer table gains no row; a model is an EUnit test.
- The per-class process is assumed, not questioned.

## Implementation

Staged as decision 9 says; each phase is shippable alone. `/plan-adr` cuts the issues after acceptance. Effort is S/M/L as in the issue labels. BT-6419, the fix of finding 1 (the two exits and the "no such class" answer for a restarting class, question 2), is already filed with its own example tests; no phase files it again, and it merges before phase 2.

| Stage | # | Phase | Effort | Components | Gate |
|---|---|---|---|---|---|
| 1 | 0 | **Measure under the real runners.** The throwaway registry model, rebuilt as an EUnit module in `runtime/apps/beamtalk_runtime/test` with decision 2's fixture rules and per-case reset, and PropEr in the `test` profile, run through `just test-isolation alone` and `reverse` on OTP 28 and 29, under cover. The module calls PropEr directly, which decision 1 allows only in the helper, so it is a measurement and does not merge; phases 1 and 2 replace it. Also records the licence exception of question 1 in `architecture-principles.md`. Replay tooling and the `erl +T 9` comparison are not built here: they wait for the first nightly failure | S | `runtime/apps/beamtalk_runtime/test`, `runtime/rebar.config`, `docs/development/architecture-principles.md` | runs clean beside the other modules in both orders on both OTPs; the real cost per 100 sequential cases, the per-case reset included, is recorded in the [companion file](0162-model-tests-evidence.md); the exception is written beside the dependency rule |
| 1 | 1 | **Dependency and helper.** PropEr in the `test` profile; `beamtalk_test_model` (`check/2`, the per-case seeds and their guard test, bounded shrinking, the counterexample file); the nightly job, its `beam-suite` action and `just test-models-soak` | M | `runtime/rebar.config`, `beamtalk_test_support`, `Justfile`, `.github/actions`, `nightly.yml` | builds without warnings on every OTP in the window (the `rebar.config` change runs the window on that pull request); `just build` and `just dialyzer` pass unchanged; the Windows `rebar3 eunit` leg passes |
| 1 | 2 | **Registry model**, nightly only, with the reflection readers of decision 2 in both forms (one command where the runtime resolves the name, resolve-then-use where the caller holds the class object) and the fixture rules of decision 2. It lands green on a `main` that has BT-6419 | M | `runtime/apps/beamtalk_runtime/test` | the model fails on mutations of current `main` that reintroduce the BT-6250 and BT-6234 bugs (`ensure_class/1` reduced to `whereis_class/1`; the BT-6234 row read reverted), because the parent commits lack `beamtalk_class_restart_limit`, which the per-case reset needs; it fails on the parent commit of the BT-6419 fix and passes on `main`; it passes `just test-isolation alone`, `reverse` and `random` beside the other modules |
| 1 | 3 | **Sequential property on the pull request** | S | `runtime/apps/beamtalk_runtime/test` | ten green nights of both properties; 100 sequential cases under 1 s under `rebar3 eunit` with cover on a CI runner, or fewer cases (question 6) |
| 2 | 4 | **Executor layer 1** (queue, stub edits), nightly, then the pull request by the same rule, after the amendment that settles its details (decision 2). Includes the short restart-gap wait as an argument or application variable | M | `runtime/apps/beamtalk_workspace/test`, `beamtalk_workspace_edit_executor` | fails when the submitter-monitor drop is removed and when `no_wait` is made to queue |
| 3 | 5 | *Replaced by decision 2d (BT-7208).* **Executor layer 2** (real edits) and the enumerated job kills | L | the same | covers the corpus's five checks; fails with the journal's roll-forward disabled; its measured cost decides whether the corpus is replaced or kept as the pull-request guard |
| 3 | 6 | *Dropped (2026-12-26, decision 3).* **Kill-test review.** For each candidate of decision 3: delete with the two proofs, or keep with a one-line reason | M | the registry and executor test modules named in decision 3 | none; the count deleted is reported |

Documentation: `docs/development/testing-strategy.md` gains a section on model tests (what a model is, the four kinds of failure, the replay command once it exists). `AGENTS.md` gains one rule line: a model failure is classified, never re-run.

**Single sources of truth.** `beamtalk_test_model` is the only caller of PropEr and the only reader of `BT_MODEL_CASES` and `BT_MODEL_SEED`. Models wait with `beamtalk_test_wait`, start and stop classes with `beamtalk_test_class`, kill with `beamtalk_test_proc:kill_and_wait/1`, remove classes by name in setup and teardown with the runtime's own removal (decision 2's fixture rules), build stub modules with `beamtalk_test_module`, set application variables with `beamtalk_test_boot:with_app_env/4` (the executor's restart-gap wait) and quiet the log with `beamtalk_test_log:quietly/1`. They add no helper for any of those. The nightly run uses `eunit-isolation.escript`; there is no second runner. Nothing crosses the Rust and Erlang boundary.

### Open questions

Questions 1, 2 and 10 were decided on 2026-12-18 and are kept here with their answers; question 10 was decided twice that day. The rest are settled by measurement in the phase named.

1. **Is a GPL-3.0-or-later test-only dependency acceptable in this Apache-2.0 repository?** PropEr is not linked into, bundled with or distributed in any Beamtalk artifact; rebar fetches it into the test profile. Other permissively licensed Erlang projects use it this way (`ra`, `khepri`); Apache CouchDB chose not to; no written justification from either side was found, and the mailing-list opinions disagree. *Decided (2026-12-18):* accepted as a test-only dependency, on three conditions. The exception is recorded in `architecture-principles.md` beside the dependency rule (phase 0). Only `beamtalk_test_model` includes a PropEr header or calls a PropEr function (decision 1), so the fallback, the in-repository runner of the Alternatives, replaces one module. And PropEr never enters a release, a bundle or the default profile. This is a project decision and not a legal opinion. If it is reversed, the stages stand with the in-repository runner and phase 1 grows from M to L.
2. **What should `update_class/2` answer for a class that is restarting?** Today, "no such class". *Decided (2026-12-18):* it resolves through `ensure_class/1`, as the read paths do since BT-6250, and answers "no such class" only when there is no row. All three forms of finding 1 are therefore bugs. BT-6419 carries the fix and merges before the model; phase 2 confirms that the model fails on the commit before that fix and passes after it.
3. **What do the executor models cost?** Not measured. Layer 1 has no compile and should be near the registry model's cost. Layer 2 at about 100 ms an edit and ten edits a case is about a second a case, which is nightly-only. *Recommendation:* build layer 1 and measure; decide layer 2's tier, and so the corpus's fate, from layer 2's own first run (phase 5). *Layer 1 measured (2026-12-26):* 25 ms a sequential and 30 ms a parallel case, about five times the registry model (decision 2c). *Decided (2026-12-26), by the owner:* layer 2 is not built and the corpus stays, on pull requests and with more scenarios in the nightly (decision 2d).
4. **Hex 1.5.0 or a git ref of PropEr?** 1.5.0 predates PropEr's OTP 29 CI. *Recommendation:* 1.5.0 if phase 0's run is clean on OTP 29, because a hex version is what `rebar.lock` and the hex bridge handle today; otherwise a pinned commit, replaced by the next hex release.
5. **Does the model find the bugs already fixed?** Not checked. *Recommendation:* make it phase 2's gate, as written, with the same check for BT-6419. If the model cannot be made to fail on the pre-fix commits, it is missing the command that matters and is not done.
6. **What does the sequential property cost under cover, beside other modules, on a CI runner?** The evidence has none of the three. *Recommendation:* phase 0 measures it under cover and in the isolation orders, and phase 3's gate checks it on a CI runner; the case count drops below 100 before any budget is raised.
7. **Does `+T` widen the races enough to matter?** Not tried. *Recommendation:* deferred with the replay tooling. When the first nightly counterexample is replayed, compare cases-to-first-failure with and without `erl +T 9`. Adopt the flag for the nightly run only if it is at least twice as fast.
8. **How large is the nightly run?** 20,000 cases per property is a starting figure from one machine. *Recommendation:* set it after ten nights so that the step takes about five minutes, half its timeout.
9. **May an edit overlap a class process that held the executor's slot when the executor died?** The executor's documentation says it can. *Recommendation:* decide it as a contract question before phase 4 asserts anything about it; layer 1 excludes the sequence until then. *Moot (2026-12-26):* there is no class process any more (BT-6714), and an edit from a constructor owner is a job like any other, which a restarted executor waits for.
10. **How is the pull-request run's generation fixed?** *Decided (2026-12-18), by the owner:* a per-case seed. Case i is generated from its own seed with `proper_gen:pick/3` and run with `proper_statem:run_commands/2`, with a guard test that two runs with the same seeds generate the same lists; checked-in sequences remain the fallback (decision 4). This replaced the answer given earlier the same day, which pinned generation by seeding `rand` before `proper:quickcheck/2`: that relied on undocumented behaviour, and one changed case shifted every later case.

## Implementation Tracking

**Epic:** BT-6421
**Issues (stage 1):** BT-6422 (phase 0), BT-6423 (phase 1), BT-6425 (phase 2), BT-6426 (phase 3)
**Issue (stage 2):** BT-7198 (phase 4)
**Issue (stage 3, as replaced by decision 2d):** BT-7208
**Blocker:** BT-6419 (the `update_class/2` fix; merges before phase 2)
**Related:** BT-6420 (finding 5), BT-6412 and BT-6415 to BT-6418 (Concuerror)
**Status:** Stage 1 implemented. Phase 0 (BT-6422), phase 1 (BT-6423), phase 2 (BT-6425) and phase 3 (BT-6426) are done: the registry model's sequential property runs in every EUnit job (100 cases, 0.69 s under cover, measured in BT-6426), and its parallel property runs nightly with the real-time check. Stage 2 (phase 4, BT-7198) is implemented: the executor's queue model runs in the nightly (decision 2c). Stage 3 is replaced by decision 2d, which is implemented (BT-7208). Nothing of this ADR is left to do. The model-test section of `docs/development/testing-strategy.md` holds the class registry contract.

## Migration Path

No user-visible behaviour changes and no user code migrates.

Inside the test suite nothing migrates either: `beamtalk_workspace_edit_interleaving_tests` stays, with its variables `BT_CORPUS_SEEDS`, `BT_CORPUS_FIRST` and `BT_CORPUS_SEED` (decision 2d).

## References
- Related issues: BT-6411 (this ADR), BT-6412 (Concuerror spike, report of 2026-12-18), BT-6414 (the race the spike found), BT-6415 to BT-6418 (Concuerror follow-ups), pull request #6680 (`just concuerror`), BT-6413 (coverage per runtime module), BT-6419 (the `update_class/2` fix, findings 1 and 7), BT-6420 (the bare stop after the unwatch, finding 5), BT-6234, BT-6250, BT-5923 (the bugs in the Context), BT-5957 (the interleaving corpus), BT-5938 (class row atomic writes), BT-6052 and BT-6066 (test hygiene), BT-6071 (ADR 0159 epic), BT-6232 (runtime complexity audit)
- Evidence: [ADR 0162 Evidence](0162-model-tests-evidence.md)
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
