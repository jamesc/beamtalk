# Edit critical section: A2 gate (ADR 0157, BT-5929)

Measures the install critical section of an edit with live actors, against a
pass target fixed before the first measurement, and probes the re-entrancy case
the ADR gates on. Production code is not changed.

```bash
just build && cargo build --release -p beamtalk-compiler-port
benchmarks/edit-critical-section/run.sh 3          # 3 VM runs per load profile, ~8 min each
escript benchmarks/edit-critical-section/reentrancy_probe.escript   # needs the same env vars run.sh sets
```

Raw reports of the run quoted in the ADR are in `results/`.

## Method

* `edit_bench.escript` boots the real `beamtalk_workspace_sup` (`workspace`
  mode: class lock, install job supervisor (BT-5923), ChangeLog, signature and
  shape stores, compiler port) in one VM and drives the **`save-method` op**
  (`beamtalk_repl_ops:request/3`), the entry LiveView, MCP and the IDE use. Each
  sample is the wall time of one op, in microseconds, `monotonic_time`.
* Live actors: 50 `BenchActor` instances (the class being edited) plus 4 x 10
  instances of four more actor classes. 4 generator processes send `tick`
  messages to all of them continuously for the whole run. `moderate` sleeps 1 ms
  between sweeps (about 45k messages/s); `saturated` does not sleep (about
  230k messages/s). Messages that fail are counted.
* World size: 135 loaded classes after boot (stdlib), then +400 and +800
  synthetic `Value` classes (535 and 935 loaded). Per world size and run: 30
  warm-up edits (discarded), 300 timed edits of `BenchActor>>work` by one
  editor, 100 timings of each whole-world index builder, then four concurrent
  editors (distinct actor classes, 75 edits each) in four modes.
* **One writer is emulated, not built**: the concurrent run goes through a
  bench-side mutex around the whole request. This is an upper bound on one
  writer's queueing (the op also validates outside the job), and is the closest
  honest stand-in until BT-5930 exists. The other mode is today's per-class
  locks. "No think" is a closed loop (worst case); "200 ms think" is four
  people or agents saving at human pace.
* Phase breakdown: a separate pass of 100 edits per run with `erlang:trace`
  call/return tracing on the phase functions. Tracing inflates times, so it is
  used for the shape (what share), not for the headline numbers.
* Percentiles are nearest-rank over the pooled samples of all runs; per-run p99
  min/median/max are printed beside them as the noise figure.

## Pass target (written before measuring)

The ADR says "the measured critical-section p99 target" without a number. This
benchmark defines it, and the owner should confirm it:

* **T1**: p99 of one edit end to end, one editor, live actors, is at most **250 ms**.
  (An edit under a quarter second reads as immediate in an editor or REPL.)
* **T2**: p99 of an edit end to end, **four editors sharing one writer, 200 ms
  think time** (queue wait plus section), is at most **1000 ms**. (Under a
  second keeps the flow of a save-and-look loop.)

Both must hold at every world size measured.

## Environment

4 vCPU VM (Linux 6.18), OTP 28, **release** compiler port,
`rebar3` default profile, commit `53ae951` of this branch on
top of `7892a45`. Scheduling noise on 4 shared cores is not controlled: the
generators and the editors compete for the same 4 schedulers.

## Results

`moderate` load, 3 runs x 300 edits (n=900 per cell), ms:

| Loaded classes | Edit p50 | p95 | **p99** | max | per-run p99 min/med/max | one editor T1 |
|---|---|---|---|---|---|---|
| 135 | 90.9 | 112.2 | **124.1** | 148.8 | 112.4 / 124.1 / 129.2 | PASS |
| 535 | 104.5 | 130.3 | **144.7** | 168.2 | 137.7 / 144.7 / 146.2 | PASS |
| 935 | 125.6 | 157.5 | **183.5** | 204.4 | 163.6 / 166.3 / 188.6 | PASS |

Four editors, 200 ms think (p99, ms), and throughput of four back-to-back editors:

| Loaded classes | per-class locks (today) p99 | **one writer p99 (T2)** | edits/s per-class | edits/s one writer |
|---|---|---|---|---|
| 135 | 135.8 | **308.3** | 37.4 | 11.1 |
| 535 | 178.3 | **359.5** | 29.8 | 9.1 |
| 935 | 198.1 | **401.4** | 26.8 | 8.3 |

Four back-to-back editors, one writer: p99 449.8 / 544.3 / 642.2 ms.

`saturated` load, **2 runs** (the third was lost to a container restart),
n=600 per cell: single-editor p99 98.3 / 111.1 / 135.1 ms; one writer, 4
editors, 200 ms think p99 197.2 / 166.3 / 290.9 ms; throughput one writer 13.1 /
11.0 / 9.6 edits/s versus per-class 36.0 / 30.6 / 25.3. Full text in `results/`.

Whole-world index builders (`build_class_module_index`,
`build_class_superclass_index`), p99: 0.2 ms at 135 classes, 0.6 / 0.5 ms at 535,
1.3 / 1.1 ms at 935. Not a cost worth a design change at this size.

Phase shape under trace (moderate, inflated; p50 of the 112 ms job): Erlang-side
BEAM compile of the generated Core Erlang (`compile_core_forms`) 63 ms (56%),
front-end compile 18 ms, load 13 ms, hot reload and activation 13 ms, ChangeLog
1 ms, index builds about 1 ms each, source store about 0. About 70% of the
section is the two compile steps, which depend on neither the actors nor the
world size.

Live actors: 0 messages failed and all 50 `BenchActor` instances alive at the end
of every run (about 19M messages per moderate run).

## What the numbers do not say

* Synthetic classes have one trivial method; a real class compiles slower, so
  the compile share (and p99) will be higher for large real classes. T1 has
  about 65 ms of headroom at 935 classes with trivial methods.
* The edited method (`work`) is not the one the generators call (`tick`), and
  every method body is a literal. A hot reload that finds actors parked inside
  the edited method for long (soft purge waiting) is not exercised.
* "One writer" is emulated by a mutex, not built. T2 includes only the queueing
  this closed-loop of four editors produces; a fifth editor, or a `load-project`
  holding the writer for seconds, would add to it. A load-project-sized edit was
  not measured.
* The `moderate` and `saturated` profiles did not order as expected
  (`saturated` was faster). I did not find out why; do not read either as a
  load-sensitivity result.
* 3 (moderate) and 2 (saturated) VM runs, one machine.
