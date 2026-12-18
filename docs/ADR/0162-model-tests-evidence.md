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
