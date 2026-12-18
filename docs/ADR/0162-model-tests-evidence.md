# ADR 0162 Evidence: A Throwaway Model of the Class Registry

This file holds the measurements behind [ADR 0162](0162-model-based-and-fault-injection-tests-for-the-concurrent-cores.md). It is a snapshot of `main` at `8e555fa` on 2026-12-18. It is not kept up to date. Decision numbers below are the ADR's.

One model was built before the ADR was written, to learn what such a model costs and finds. The class registry was chosen over the executor because a class starts from a plain map (`beamtalk_object_class:start/2`): no compiler port, no workspace, no `meck`. The model is the one in decision 2, with three class names (two with a backing module, one without) and three selectors. The code is not in the repository.

## Setup

PropEr 1.5.0 from hex.pm, OTP 28, a 4-core Linux machine, the runtime at `8e555fa` built with `just build`. One `erl` node with the class registry tables, `beamtalk_class_sup` and `beamtalk_class_monitor` started, the restart limit lifted through `class_restart_limit`, and the logger silenced.

## Scaffolding

| | |
|---|---|
| Model module | 290 lines: about 70 of model (state, generator, `next_state`, postconditions), 115 of wrappers around the runtime calls, 60 of fixture, 30 of properties |
| Stubs | Two modules generated with `compile:forms/1`, each exporting `__beamtalk_meta/0` and `has_method/1`, so that a killed class is restarted and not removed. 15 lines |
| Mocks | None |
| Production changes | None |
| Changes to the model before it mostly passed | Ten, one per failure in the table below and its variants |

## Time

| Run | Time | Per 100 cases |
|---|--:|--:|
| Sequential, 100 cases, three runs | 0.13 to 0.17 s | 0.13 to 0.17 s |
| Sequential, 5,000 cases | 5.4 s | 0.11 s |
| Parallel, 300 cases, nine passing runs | 0.73 to 0.90 s | 0.24 to 0.30 s |
| Parallel, 5,000 cases (failed at case 3,959) | 17.9 s to the failure | 0.45 s |
| One whole `erl` run of 100 cases, with node start and fixture | 0.7 to 0.9 s | |

A failing run costs more than a passing one, because of shrinking and of calls that wait on a dying process: the first run, which failed with an exit from a dead process, took 28 seconds for 77 cases and 6 shrink steps. That was one run and was not investigated.

None of these figures includes the per-case reset, the per-case `quietly/1` or the settled kill that decision 2's fixture rules and decision 4 require. Phase 0 of the ADR measures them.

## What it found

In order, each from the first failure of a run:

| # | Found after | Shrunk to | What it is |
|--:|---|---|---|
| 1 | 77 sequential cases | `define(A, _)`, `kill(A)`, `redefine(A, _)` | **Runtime finding, in part a contract question.** `beamtalk_object_class:update_class/2` resolves the class with `whereis_class/1` and then calls the pid. Three forms appeared. An exit `noproc` when the class dies between the lookup and the call, and (in the parallel run) an exit `normal` when it races a deliberate removal: the function's spec has no exit, so these are bugs. `{error, {class_not_found, A}}` for a class that exists and is restarting: the code returns it on purpose for an unregistered name, and whether a restarting class should get it was a contract question (decision 6), since decided: it should not (question 2). `beamtalk_class_builder:start_or_update/2` reaches all three on the reload path, after `start/2` answered `already_started`. It is the write-side case of BT-6250, which fixed the read side. BT-6419 carries the fix |
| 2 | 95 sequential cases | `define(A, _)`, `kill(A)`, `define(A, _)` | **Model bug.** The model said a second `define` of a crashed class answers "already there". The runtime starts it fresh, which is what `start_or_update/2` relies on. The command became register-or-update |
| 3 | 23 parallel cases | `define(C, _)`, then `kill(C)` beside `kill(C)` | **Model bug.** Two killers both found the process alive. The kill's answer is not part of the contract |
| 4 | 189 parallel cases | `kill(B)` beside `define(B, _)` | **Contract gap.** `start/2` answered `{error, killed}`: the kill landed inside `init/1`. A separate probe killed a starting class 300 times; all 300 died before the row was published and left nothing behind. A kill later in `init/1`, after the row is published and before `beamtalk_class_monitor:watch/2`, was not reached and is not ruled out |
| 5 | under 300 parallel cases (count not recorded) | `define(B, _)`, then `kill(B)` beside `remove(B)`, `redefine(B, _)` | **Model bug: the wrapper did not remove the way the runtime does.** The throwaway's `remove` called `gen_server:stop/1` on a watched class. A stop that loses a race with a crash exits, and the monitor restarts the class, so the removal did not happen. The runtime's own removal calls `beamtalk_class_monitor:unwatch/1` before the stop for exactly this reason (`beamtalk_behaviour_intrinsics.erl`, the class removal), and `beamtalk_test_class_teardown:stop_class_process/1` does the same in tests (BT-3810). What is left for the real path is narrower and was not reproduced: the stop there is still a bare `gen_server:stop/1`, which exits if the class dies between the unwatch and the stop. BT-6420 tracks that case |
| 6 | under 300 parallel cases (count not recorded) | `kill(B)`, `methods(B)` beside `remove(B)` | **Contract gap.** `methods/1` exits `noproc` for a pid whose class was removed. `beamtalk_object_class_read:instance_methods_safe/1`, which `methods/1` calls, documents the exit. Decision 2's rule for calls that take a class object or a pid (resolve, then use, as two commands) comes from this finding |
| 7 | between 2,700 and 3,000 parallel cases in one series of runs, and 3,959 in another | `define(B, _)`, then `define(B, _)` beside three `kill(B)` | Finding 1 again, past the two retries the wrapper had been given. This counterexample failed 497 of 500 replays. BT-6419 covers it |

Also one scaffolding bug (the `remove` wrapper did not expect the exit shape of a stop that was killed).

## What the numbers say

- One runtime finding (finding 1, seen twice) in a core that had two audits and two bug-fix issues in the same fortnight, from 290 lines and about a second of machine time. It is not severe: it needs a crash at the same moment as a reload. It is the kind the issue describes, a window nobody wrote a test for.
- Five of the seven failures were the model or the contract, not the runtime. One of them (finding 5) was the model removing a class in a way the runtime deliberately does not, which is the wrapper-fidelity risk of decision 2 in its plainest form. That ratio is the real cost of a model, and it is paid mostly in the first days. It is also the product: after it, the model is a written statement of what each call answers after a crash, which the runtime did not have.
- Sequential cases with a kill command found the first bug. The parallel property was needed for findings 3 to 7.
- Shrinking worked: 27 sequential commands to 3, and a parallel case of 20 commands to 3.
- Sampling is slow at narrow races. Finding 7's sequence was generated once in about 3,000 cases, and then failed almost every replay. A 100-case run would not have found it; a nightly run of 20,000 would, most nights.

## What it did not show

- It did not drive `beamtalk_behaviour_intrinsics`, so it could not have found BT-6234. The extensions in decision 2 are for that.
- It was not run against the commits before the BT-6250 and BT-6234 fixes. Whether the model would have found those two bugs is not known. Phase 2's gate is that check.
- It was not run on OTP 29, on a CI runner, under cover, or inside an EUnit node beside other modules. It started its own class monitor with the restart limit lifted and silenced the logger for the whole run; the fixture rules of decision 2 allow neither, and the per-case reset they require instead was not measured. Phase 0 does all of that.
- It never fixed generation. Seeding `rand` before `proper:quickcheck/2`, the mechanism first proposed for decision 4, was checked separately, on generation only: two runs seeded alike generated the same 50 command lists, and a different seed generated different ones. The per-case seed that decision 4 now uses (`proper_gen:pick/3`) was not tried.
- No edit executor model was built. Its cost is estimated from ADR 0157's measurements, not measured.

## Phase 0 measurements

Phase 0 of the ADR ([BT-6422](https://linear.app/beamtalk/issue/BT-6422)) rebuilt the throwaway as an EUnit module under `runtime/apps/beamtalk_runtime/test/` and ran it where decision 2 and decision 4 need it to run. The module calls PropEr directly, which decision 1 allows only in `beamtalk_test_model`, so it is **not merged**. It is on the branch [`claude/bt-6422-model-measurement`](https://github.com/jamesc/beamtalk/tree/claude/bt-6422-model-measurement) (one commit on top of `60cff5e`, with the `runtime/rebar.config` change that adds PropEr 1.5.0 to the `test` profile). Phase 2 writes the real model.

### What was measured, and on what

| | |
|---|---|
| Machine | A 4-core cloud container: Intel Xeon @ 2.10 GHz, 15 GB, Linux 6.18. Not a CI runner |
| Commit | `60cff5e` (`main`) plus the model branch |
| OTP | 28.5 (`erts 16.4`) and 29.1.3 (`erts 17.1.2`, installed with mise). The window in `otp-support.toml` is 28 to 29 |
| PropEr | 1.5.0 from hex.pm |
| Runner | `just test-isolation alone` and `just test-isolation reverse` over the whole runtime suite (335 modules, 14,320 tests), and `rebar3 eunit --module=beamtalk_class_registry_model_tests` for the timings, with `--cover=false` and with `--cover` |
| Model | The commands of decision 2's table, three class names (two backed by a stub module from `beamtalk_test_module:meta_module/2`, one without), three selectors, the monitor and `beamtalk_class_sup` started through `beamtalk_test_boot:ensure_server/1`. Kills go through `beamtalk_test_proc:kill_and_wait/1`. Before each case, and in teardown, each class is removed by name: `beamtalk_class_monitor:unwatch/1`, then `gen_server:stop/1` of a live process, or `beamtalk_object_class_teardown:remove_dead_class_registration/2` for a dead class whose row is left. Each case runs inside `beamtalk_test_log:quietly/1`. The restart limit is not lifted |
| Cases | `proper_statem:commands/1` with `max_size` 40, no shrinking. Case generation was random here, not seeded per case (`pick/3` is phase 1's work) |

### Does it run clean beside the other modules?

| OTP | `alone` | `reverse` |
|---|---|---|
| 28.5 | 335 modules, 0 failed, 234 s | 335 modules, 0 failed, 532 s |
| 29.1.3 | 335 modules, 0 failed, 243 s | 335 modules, 0 failed, 531 s |

These ran the **sequential** property, 100 cases, with a settled kill. The model module took 0.5 s in its own node. Nothing else in either order failed because of it, and it failed nothing else. `random` was not run, which phase 2's gate asks for.

PropEr 1.5.0 **builds on OTP 29.1.3**. It prints six warnings (four `'catch ...' is deprecated`, two `ambiguous call of overridden auto-imported BIF is_record/1`) and no errors, and the property ran. That answers [ADR question 4](0162-model-based-and-fault-injection-tests-for-the-concurrent-cores.md#open-questions): phase 1 pins **1.5.0 from hex**, not a git commit. The warnings come from the dependency, whose compile options are its own. Phase 1's gate (the window runs on the `rebar.config` change) is the check that they stay warnings.

### Cost per 100 sequential cases

Time is wall time of `proper:quickcheck/2` for the whole property: generation, the per-case reset, `quietly/1`, the commands and the settled kill. Each cell is the range over three runs, except the 5,000-case row, which is one run.

| Run | OTP 28.5 | OTP 29.1.3 |
|---|--:|--:|
| 100 cases, settled kill, no cover | 216 to 282 ms | 308 to 436 ms |
| 100 cases, settled kill, `--cover` | 300 to 354 ms | 259 to 540 ms |
| 5,000 cases, settled kill, no cover | 314 ms per 100 | 469 ms per 100 |
| 100 cases, kill not settled (nightly form), no cover | 153 to 242 ms | 113 to 164 ms |

Against the throwaway's 110 to 170 ms, the per-case reset, `quietly/1` and the settled kill cost about **two times** as much: a pull-request run of the 100 sequential cases takes about 0.2 to 0.5 s here. That fits decision 4's one second budget with no timeout allowlist line, on this machine, but the margin is two to four times and not the ten the throwaway suggested. Cover does not move it past the noise. The 4-core container is not a CI runner: phase 3's gate still checks it there, and keeps the case count at 100 or lowers it (question 6).

### Parallel rate

300 parallel cases (`parallel_commands/1`, `run_parallel_commands/2`), the nightly form, with the `define` and `redefine` wrappers retrying up to 20 times on the three forms of finding 1:

| Run | Time per 100 cases |
|---|--:|
| OTP 28.5, about ten runs of 100 to 300 cases | 123 to 1,086 ms, with a wide spread; the passing runs took 570 to 1,086 ms |
| OTP 29.1.3, one run | 359 ms (the run failed, so this is the time to the failure) |

The parallel property **does not pass reliably**: of about ten OTP 28 runs of 100 to 300 cases, five failed, and the one OTP 29 run failed. That is expected before BT-6419 merges and it is not a gate of phase 0. A failing parallel run costs less than a passing one here (it stops at the failing case), which is the opposite of the throwaway's 28 second failure. The 20,000-case nightly figure of "about a minute" in decision 4 needs the passing rate, which is 0.6 to 1.1 s per 100: **20,000 cases are 2 to 3.5 minutes**, not one.

### Failures, classified (decision 6)

| What failed | Where | Class |
|---|---|---|
| `responds` answered `false` for a selector the model had just defined, on a module-backed class | sequential, first run | **Model bug, fixed in the model.** `update_class/2` and `start/2` take a module-backed class's selectors from its module's `__beamtalk_meta/0`, not from `instance_methods` in the `ClassInfo`. The throwaway's `define` and `redefine` on a backed class did not change the class. The model now says a backed class has its module's selectors, whatever it is defined with. This is a correction of the throwaway's model (decision 2's table says `define` sets `Sels`; it holds for a class without a module only) |
| `{error, {class_not_found, N}}` from `update_class/2` inside `define`, for a class that exists and is restarting | parallel | **Runtime bug, BT-6419** (finding 1). The wrapper's retry hides it up to 20 times |
| An exit `{noproc, {gen_server, call, [_, {update_class, _}]}}` or `{normal, ...}` from `update_class/2` | parallel | **Runtime bug, BT-6419** (finding 1) |
| An exit `{killed, {gen_server, call, [_, {update_class, _}]}}` from `update_class/2` in `define`, in one run of 300 | parallel | **Runtime bug, the same family** as the two above: the class dies between `whereis_class/1` and the call. A third exit shape that BT-6419's description (`noproc`, `normal`) does not list. Not filed separately: BT-6419's fix (resolve through `ensure_class/1` and no exit) removes all of them. Phase 2 should have BT-6419 name it |
| `no_possible_interleaving` after `remove(B)`, `lookup(B)` returning a pid, beside `redefine(B, _)` and `kill(B)` | parallel, one counterexample read | **Runtime or contract, BT-6420's family** (finding 5): a kill that lands between the unwatch and the stop of a removal leaves the row, and the next `ensure_class/1` restarts the class from it, so `lookup` after `remove` answers a pid. Not reduced further |
| 5 of 8 runs of 100 sequential cases failed when the kill did **not** wait for the restart to settle (OTP 28), and 2 of 3 on OTP 29 | sequential, nightly form | **Expected, and it is decision 4's reason for the settled kill.** A command that follows a kill inside the recovery window meets finding 1. With the settled kill, every run of 100 cases and the 5,000-case run passed on both OTPs |

No failure needed a new issue. BT-6419 and BT-6420 already carry the runtime failures. The model bug above is a finding about decision 2, not about the runtime: phase 2's table should say that `define` and `redefine` on a backed class do not change its selectors.

### What this changes in the ADR's numbers

- The sequential budget: **0.2 to 0.5 s per 100 cases**, not 0.11 to 0.17 s. Question 6 stays open until a CI runner has measured it.
- The nightly parallel estimate: **2 to 3.5 minutes for 20,000 cases**, not about one (decision 4).
- Question 4 is answered: PropEr 1.5.0 from hex builds on OTP 29.1.3, with warnings from the dependency.
- Not measured here: `random` order, a Windows runner, a CI runner, `erl +T`, replay.
