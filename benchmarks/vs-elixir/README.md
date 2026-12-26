# Beamtalk vs Elixir microbenchmarks

Where does Beamtalk pay extra per operation, compared with the equivalent
Elixir on the same BEAM? Each row runs one operation N times on both sides,
in the same node and the same loop shape, and reports what it costs in
reductions, heap words and time. Each Beamtalk row also records what the
compiler emits for it and what the runtime then calls, so a number comes with
its cause.

This is research input for a static dispatch / zero-overhead sends ADR. It
changes nothing in the compiler or the runtime.

## Running it

Benchmarks measure the code a release ships, so they need `--optimize` (BT-6099): a default build
adds development checks. Before BT-7052 it also skipped the SSA optimiser, which made row 11f 3x
slower (191 ns against 60 ns). `run.sh` and `benchee.sh` build with `--optimize` and print
`# beamtalk BEAM profile: optimized` in the run header; they need a compiler that has the flag.

```bash
just bench-vs-elixir                      # 7 interleaved rounds, all rows
just bench-vs-elixir bench 9 1a,7a,12b    # 9 rounds, chosen rows (row "0" always runs)
just bench-vs-elixir profile              # per-row function call counts
just bench-vs-elixir invalidate 20        # invalidate/1 over N subclasses x K static call keys
```

or `benchmarks/vs-elixir/run.sh [--layouts N] [bench|profile|invalidate] [ROUNDS] [ROWS]`. The script
builds the Beamtalk package with `beamtalk build --force --optimize`, compiles the mix
project, compiles the harness, then starts one `erl` node with the Beamtalk
runtime and stdlib, Elixir, and both sides' modules on the code path.
`BEAMTALK=/path/to/beamtalk` picks the compiler; its sysroot supplies the
runtime and stdlib (an installed `dist/` or a dev tree's `runtime/`), which is
how the in-flight PRs below were measured. Elixir comes from the repo's
`.tool-versions`.

## Code layouts (BT-6669)

Where the JIT places a module's machine code moves a timing by tens of percent
with no change to the code it runs (BT-6661: `benchmarks-game`'s binary-trees
by up to 40%). Rounds repeat one layout, so they agree with each other and do
not show it. `--layouts N` (1 to 13, default 1) times the same build under N
layouts and prints one report per layout, each after a `# layout i/N (pad P)`
line. A layout loads an unrelated module of P trivial functions before anything
else (`erl -s padP start`), which moves every module loaded after it; the first
is no pad at all, so 1 is a plain run. The method and pad sizes are
`bench/bench.py --layouts` in beamtalk-examples; the code is
[`../layouts.sh`](../layouts.sh), shared with `../dispatch-overhead/run.sh`.

To compare two builds, run each with `--layouts 5` or more and compare the two
results with the nightly's script:

```bash
BEAMTALK=/path/a/beamtalk benchmarks/vs-elixir/run.sh --layouts 5 bench 5 7a,16a > a.md
BEAMTALK=/path/b/beamtalk benchmarks/vs-elixir/run.sh --layouts 5 bench 5 7a,16a > b.md
python3 scripts/ci/vs_elixir_nightly.py parse a.md --out a.json
python3 scripts/ci/vs_elixir_nightly.py parse b.md --out b.json
python3 scripts/ci/vs_elixir_nightly.py compare b.json --baseline a.json
```

A difference that matters moves both the best and the median over the layouts.

| Path | What |
|---|---|
| `beamtalk/src/vb_bench.bt` | the Beamtalk rows: class methods of the sealed, stateless `VbBench` |
| `beamtalk/src/vb_*.bt` | fixtures: Values (sealed and open), a subclass, an actor, sealed and open class-side methods |
| `elixir/lib/ve_bench.ex` | the Elixir rows, `VeBench.<row>(n, ctx)` |
| `elixir/lib/fixtures.ex` | structs, a protocol with two implementations, a `defdelegate`, a GenServer |
| `beamtalk/native/vs_ffi.erl` | the row 13d callee: a spec'd `ok`-returning function in the package's own `native/` dir, the only place the compiler reads a user module's spec from |
| `harness/vs_bench.erl` | the row table, the measurement, the report, the profiler |
| `results/` | the runs this README quotes |

## Nightly subset (BT-4844)

The nightly workflow (`.github/workflows/nightly.yml`, job `vs-elixir-bench`,
Linux only) runs a short, time-gated subset of this benchmark and compares it
with the last seven stored nights. Nothing else in this directory changes.

| | |
|---|---|
| Rows | 7a-7d (actor sync read, state update, cast, `self hasField:`) and 16a-16d (actor start-up: async start + `continueWith:` + stop, with args, plain `Actor` spawn + stop, 100 in flight) |
| Report-only rows | 5d, 5e (`BENCH_REPORT_ROWS` in the workflow): a `super` send on the instance side (`s base`, whose override is `super base`) and on the class side (a class method that is `super double: x`), each against an Elixir `defoverridable` override that calls `super`, which compiles to a local call. Each row is the outer send plus the `super` send. They are timed with the other rows and are in the `vs-elixir-nightly-report` artifact; they are not in `results.json`, so they are not compared with an earlier night and have no threshold. They add about 15 s to a measurement on a 4-vCPU container (BT-6850) |
| Row `start` | not a row of this benchmark: [`../boot/escript.sh`](../boot/README.md#a-one-line-escript) runs a one-line Beamtalk escript and the same program in Erlang nine times each, taking turns. A pair counts as a layout, and the same comparison, threshold and confirmation apply. It adds about 13 s to a measurement (BT-7054) |
| Rounds | 5 (`BENCH_ROUNDS` in the workflow); row 0 always runs |
| Layouts | 5 (`BENCH_LAYOUTS` in the workflow), each with its own 5 rounds (see [Code layouts](#code-layouts-bt-6669)) |
| Recorded | Beamtalk ns/op, reductions/op and words/op, net of the loop baseline, plus Elixir ns/op measured in the same node as a control. ns/op is from the untraced timed pass (see Method); it was taken under the GC trace until `results/bench-untraced-time.md`, so the first night after that change compares untraced figures with a traced baseline (rows 16a-16d drop sharply and pass; 7a-7d move less). The control is each row's Elixir equivalent; for 16a, 16b and 16d it was the bare `spawn_monitor` floor until `results/bench-equivalents.md`, so the first night after that change compares a lower BT/EX ratio with a baseline taken against the floor (it passes, and becomes the new baseline) |
| Gate | Time only: Beamtalk ns/op **relative to the Elixir ns/op of the same row** (BT/EX), taken per layout (both sides are timed in the same node and rounds). A row is *over the threshold* when **both** its best and its median BT/EX over the layouts are more than **35%** above the baseline's (`THRESHOLD_PCT`), or when a baseline row is missing tonight (a row must be in every layout's report). `ok (layout)` in the table marks a row where only one of the two is over. Reductions and words are shown, never gated: BT-4842 showed reductions staying flat while latency rose 5x |
| Confirmation | A row **fails the night only when it is over the threshold in two measurements on different runners** (BT-4853). When the first comparison finds a row over, job `vs-elixir-confirm` runs the same rows on a fresh runner in the same nightly and compares with the same baseline; the night fails only for rows over in both. A row over in the first measurement only is reported as "not confirmed" in the job summary and the night passes. A normal night does not start the second job. A retry inside one job would not count: runner speed is the noise, and the retry shares the runner |
| Baseline | the `vs-elixir-nightly` artifacts (`results.json`) of the latest 7 earlier runs on the same branch (`BASELINE_NIGHTS`): each row's best is compared with the median of their bests, its median with the median of their medians (see [Why seven nights](#why-seven-nights)). It is uploaded only when the night passes, so a confirmed regression never becomes part of the baseline. A night that passes because a row was not confirmed stores that row at its **old baseline figures** (tonight's figures for the other rows), so a slow drift cannot ratchet the baseline up |
| First runs | no earlier artifact: the table shows the current figures, the check passes and the night is stored. A row that only one or two stored nights have (also a row just added) is compared and shown as `over, not gated`, and the night is stored: a failing night is not stored, so a single lucky night would otherwise stay the baseline |
| Output | a before/after table in the job summary on every run (and a second table from the confirming job when it runs); the full report is the `vs-elixir-nightly-report` artifact (`vs-elixir-nightly-report-confirm` for the second measurement) |

A row whose Elixir control is under 0.5 ns net is shown but not gated. The summary shows raw ns and the Elixir control beside the gated ratio.

### Why best and median, and why 35% (BT-6669)

Eight runs of one build, 5 layouts and 5 rounds each, on a shared 4-vCPU cloud
container (OTP 28, Elixir 1.20.1). "Worst rise" is the largest increase of a
row's BT/EX from any of the 8 runs to any other, all of them the same code, so
all of it is noise:

| Row | Spread over the layouts of one run (median run) | Worst rise, one layout | Worst rise, best | Worst rise, median | Worst rise, both (the gate) |
|---|--:|--:|--:|--:|--:|
| 7a | 39% | +70% | +29% | +28% | +21% |
| 7b | 43% | +56% | +23% | +27% | +14% |
| 7c | 31% | +51% | +41% | +23% | +20% |
| 7d | 35% | +81% | +30% | +51% | +30% |
| 16a | 71% | +106% | +41% | +31% | +31% |
| 16b | 74% | +174% | +53% | +73% | +32% |
| 16c | 56% | +131% | +43% | +35% | +32% |
| 16d | 19% | +97% | +37% | +32% | +32% |

* One layout, what the nightly timed before, rose by up to 174% between two
  runs of the same build. The best or the median alone still reaches 53% and
  73%. A rise in **both** stayed at or below +32%.
* **35%** is just above that. The old 45% was set just above the worst rise of a
  single layout across nightly runners (+39%, BT-4853), and later `main`
  reports move more than that (7c: BT/EX 2.17 to 3.70 from one report to the
  next, with the same reductions).
* The measurement above is on one machine. Between two nightlies the runners
  also differ; the confirming job covers a row that a runner pushes over, and
  the nightly table shows both rises and both times for every row, so the
  threshold can be revisited from the nightlies.
* The confirmation rule does not remove baseline noise: both measurements are
  compared with the same baseline. Taking the baseline from seven nights does
  (see the next section).
* The first night after this change compares 5 layouts with a baseline taken
  from one, which counts as both its best and its median: it errs towards
  passing for that night.

Cost: on the same container these rows took 25 s with one layout and 119 s with
five (both with the package build), so about 1.5 minutes more in a job that runs
8 to 15 minutes of its 30. The 5 rounds per layout stay.

### Why seven nights

One night is not a baseline. On 2026-12-26 row 7c failed in both measurements
(best 1.7 to 2.6, median 1.9 to 3.0 times Elixir) with nothing slower: the
baseline was one night whose 7c was the lowest of all. A run of the *same commit*
as that baseline, an hour before it, had 3.0 and 3.2. The confirming job could
not help, since it compares with the same night. Nine alternating pairs of runs of
the two commits on one machine gave a median of 2.48 for both.

Row 7c moves most because a cast is the one row where the sender does not wait.
When the actor runs on another scheduler, each cast also pays for crossing
cores, which adds about the same time to both sides and so lowers the ratio.
One build, one machine, two runs each (ns per cast, `run.sh bench 5 7a,7c`):

| | Beamtalk | Elixir | BT/EX |
|---|--:|--:|--:|
| 4 schedulers | 989, 903 | 374, 350 | 2.6, 2.6 |
| `ERL_FLAGS="+S 1:1"` | 683, 749 | 190, 192 | 3.6, 3.9 |

The nightlies show the same: with Beamtalk's cast at 518 ns in the baseline and
524 ns in the failing night's first measurement, Elixir's went from 300 to 166.

The 11 measurements with 5 layouts from 2026-12-23 to 2026-12-26, each compared
with the others as if they were its baseline (worst rise in both best and median;
35% is the gate):

| Row | One night | Pairs over 35% | Median of 7 nights | Over 35% |
|---|--:|--:|--:|--:|
| 7c | +74% | 18 of 110 | +17% | 0 of 1320 |
| 16b | +36% | 1 of 110 | +14% | 0 of 1320 |
| the others | +28% | 0 | +14% | 0 |

The threshold is unchanged, and a real slowdown is found about as often: with every
Beamtalk time multiplied by 1.6, 7c is over in 68% of the comparisons (70% with
one night), and each of the other rows in as many or more than before. A slowdown under
the threshold also stays in the table for about four nights instead of one, since
it has to be in most of the seven nights before it becomes the baseline. To accept a slowdown on purpose, rename
the artifact (`ARTIFACT_NAME` in the workflow) in the change that causes it: the
next night is then a first run, and the rows are reported but not gated until
three nights are stored (`BASELINE_MIN_NIGHTS`). Fetching the six extra files adds a few seconds
to the job. `results.json` and the job summary now name the runner's CPU.

To try it on a branch: run the Nightly workflow with `workflow_dispatch`,
`bench_only` set (skips the macOS, Windows and dist jobs). The first dispatch
on a branch has no baseline; later ones compare with the last passing runs of
that branch, and gate only from three of them. `baseline_branch` points a run at
another branch's nights (for example `main`). `threshold_pct` overrides the
threshold for the run: a tight value such as `0`, with at least three baseline
nights, makes the first comparison find rows over, which starts
`vs-elixir-confirm` and shows the "not confirmed" / confirmed report.
The comparison and the gate are `scripts/ci/vs_elixir_nightly.py` (tests:
`just test-vs-elixir-nightly`); the rows are run by the composite action
`.github/actions/vs-elixir-bench`, shared by both jobs.

## Benchee for the concurrent rows (BT-4935 spike)

`benchee.sh` (`just bench-vs-elixir-benchee`) runs rows 16a-16e under
[Benchee](https://github.com/bencheeorg/benchee) in a node set up as `run.sh`
sets it up (same build, same code path, `vs_bench:boot/0`). Each row is one
Benchee job whose scenarios call the same `VbBench` class method and the same
`VeBench` equivalent function the harness calls (the table below was measured
against the bare `spawn_monitor` floor for 16a, 16b and 16d, before
`results/bench-equivalents.md`), with N = 1. Benchee is a `:bench`-env
dependency of the Mix project only (`MIX_ENV=bench`); `run.sh`, the nightly
workflow and the harness rows are unchanged. Knobs (env): `BENCHEE_PARALLEL`,
`BENCHEE_TIME`, `BENCHEE_WARMUP`, `BENCHEE_ROWS`, `BENCHEE_N`,
`BENCHEE_SAVE` / `BENCHEE_LOAD` (save a run, compare a later one),
`BENCHEE_OVERHEAD=1` (empty function and no-op Beamtalk call only);
`ERL_FLAGS="+S 1:1"` picks the scheduler count.

Measured on a shared 4-vCPU Intel Xeon 2.30GHz cloud container (15.7 GB),
OTP 28.5, Elixir 1.20.1, Benchee 1.5.1, `beamtalk` edge build `cc33345`; 5 s
measurement + 2 s warm-up per scenario, 3 identical runs per configuration.
Each cell is the median of the three runs' medians; "spread" is
(max - min) / min across the three runs' medians. Compare only within this
table.

| Row | Config | Benchee BT | Benchee EX | spread BT / EX | Benchee BT p99 | Harness BT | Harness EX | spread BT / EX |
|---|---|--:|--:|--:|--:|--:|--:|--:|
| 16a | 1 sched | 10.1 µs | 0.94 µs | 3% / 2% | 30.6 µs | 28.4 µs | 1.31 µs | 1% / 1% |
| 16a | 4 sched, par 1 | 16.9 µs | 1.08 µs | **115%** / 2% | 62.4 µs | 45.8 µs | 1.86 µs | 24% / 9% |
| 16a | 4 sched, par 4 | 30.7 µs | 2.13 µs | 6% / 61% | 99.5 µs | - | - | - |
| 16c | 1 sched | 10.8 µs | 3.09 µs | 2% / 1% | 32.2 µs | 27.4 µs | 4.10 µs | 6% / 2% |
| 16c | 4 sched, par 1 | 13.4 µs | 3.35 µs | 1% / 2% | 36.7 µs | 43.1 µs | 4.92 µs | 14% / 5% |
| 16c | 4 sched, par 4 | 56.2 µs | 10.9 µs | 46% / 89% | 163 µs | - | - | - |
| 16d (100 per op) | 1 sched | 1.03 ms | 71.6 µs | 6% / 1% | 1.78 ms | 2.91 ms | 112.8 µs | 3% / 2% |
| 16d | 4 sched, par 1 | 1.42 ms | 84.8 µs | **1.4%** / 18% | 2.23 ms | 3.37 ms | 230 µs | **49%** / 9% |
| 16d | 4 sched, par 4 | 3.59 ms | 166 µs | 36% / 35% | 12.5 ms | - | - | - |

16b tracks 16a within a few percent in every configuration. Observations:

- **Same code, different numbers.** The harness reports 2-3x higher
  Beamtalk times than Benchee (16a: 28 µs against 10 µs at one scheduler).
  Not batch size: Benchee at N = 2000 gives 10.8 µs/op. The cause is the
  harness's GC trace of every process in the node around each timed call,
  which costs more the more processes a row starts. With
  `VS_BENCH_NO_TRACE=1` (trace off, one scheduler, 3 runs, 7 rounds each; at
  the time the harness timed the traced pass, so this switch was the only way
  to get untraced time) the
  gap closes: 16a BT 11.1 µs / EX 0.96-0.99 µs (Benchee 10.1 / 0.94), 16c BT
  11.9-12.1 / EX 3.2 (Benchee 10.8 / 3.09). With the trace on: 16a 28.0-28.7
  / 1.32-1.39, 16c 26.6-27.1 / 4.06-4.08. So tracing inflates Beamtalk 2.2-2.6x
  and Elixir 1.3-1.4x, which overstates the Beamtalk/Elixir time ratio for
  process-start rows (16a: 21x traced, 11.5x untraced). Only rows 16a and 16c
  at one scheduler were checked. Use Benchee, or the harness with the trace
  off, for the time of a row; the harness's reductions and heap words need the
  trace and are unaffected.
- **Noise.** At one scheduler, identical runs agree within 1-6% on both
  tools. At four schedulers the harness's 16d varies by 49% across three runs
  (the BT-4854 "up to 40%"); Benchee's 16d varies by 1.4%, because it takes
  5 s of samples (thousands of batches) where the harness takes 7 rounds.
  Benchee does not make every row stable: 16a/16b at four schedulers had one
  run at 2x the others (13.5, 16.9, 29.0 µs medians) with a narrower
  within-run spread than the other runs, so Benchee's standard deviation did
  not warn of it. Run-to-run shifts here are regime changes (the container's
  scheduling), not within-run variance. Benchee's reported standard deviation
  is 100-2000% on most rows because of rare multi-millisecond outliers; use
  the median and p99.
- **Differences outside the noise.** Beamtalk against Elixir is 3-22x across
  all rows and configurations, far outside any spread seen. Two identical
  runs of the same code differ by more than a 10% threshold on 16a/16b with
  4 schedulers, so a gate on those rows needs the spread, not one number.
- **Parallel.** With `parallel: 4`, per-call latency rises 2-4x (16c BT:
  13.4 to 56.2 µs). Throughput gains about 2x for 16a and none for 16c, so
  this measures contention in the start path, a different question from the
  single-caller cost.
- **Dynamic spawn (16e).** 16c with the class in a variable. 16c's literal
  `VbCounter spawn` is a direct call in the caller and never entered the class
  process, so it cannot show a queue there; 16e can. Compare the two at
  `BENCHEE_PARALLEL=4` or more: 16e should stay close to 16c. When dynamic
  spawns ran in the class process, 4 callers together got no more than about
  51 K a second, against 167 K after BT-6706 (4 cores). The nightly does not
  run 16e: it has one caller, where a queue does not show.
- **Measurement overhead.** An empty Benchee function costs 29-30 ns
  (median) / 31-34 ns (mean). A no-op Beamtalk class call (`asyncStartRun: 0`)
  and a typed `a + 1` row (11b) have a median of 32-33 ns, 3 ns over empty,
  but means of 103-147 ns: a few multi-microsecond outliers (GC, scheduling)
  per million samples. Medians can be trusted for operations of about 300 ns
  and up (overhead at most 10% and a stable 30 ns to subtract); means and
  standard deviation only from tens of microseconds. The per-operation rows in
  the tens of nanoseconds stay on the harness (confirmed: they are at or below
  the 30 ns floor).
- **Save and compare.** `BENCHEE_SAVE=a` then `BENCHEE_SAVE=b BENCHEE_LOAD=a`
  prints both runs side by side and "x slower" by mean ips. It does not test
  significance and sets no exit status, so it cannot gate by itself. It could
  feed BT-4853's gate through a small script that reads the saved files.

## Method

**One loop shape on both sides.** Every Beamtalk row is

```beamtalk
last := 0
n timesRepeat: [last := <operation>]
last
```

Because the block assigns `last`, the compiler inlines `timesRepeat:` as a
local `letrec` loop that carries `last` as a loop argument. The Elixir side's
`defbench` macro writes the same loop: count up from 1 with `=<`, carry the
last result. The result is live on both sides, so neither compiler can drop the
operation as dead code. Row `0` runs the loop with a constant body; every
figure below is net of its own side's row `0`. Both sides cost 1 reduction and
0 words per iteration for the bare loop.

**Equivalent, not floor.** The ratio columns compare each Beamtalk row with
the *same program written in ordinary Elixir* (the equivalent): an actor start
against a GenServer start, an FFI call against a direct remote call. Some rows
also list a *floor*, the cheapest thing the BEAM can do for the operation (a
bare `spawn_monitor` for an actor start), which shows how much of the gap is
left to remove but is not the same program. The harness marks every Elixir
function `equivalent` or `floor` (`ex_kind/1`), prints the kind of the one the
ratio is taken against in the Results table's "Elixir side" column and the
kind of every alternate, and refuses to run a row whose first Elixir entry is
a floor. The loop rows (`0`, `0b`) are the exception: their Elixir side is the
loop itself. Rows 16a, 16b and 16d compared with the floor until
`results/bench-equivalents.md`, which shows the effect (16a: 11.5x against
the floor, 8.2x against the equivalent, 3.7x with the GC trace off); rows 13a,
13b, 13c and 13e compared with `apply/3` and now compare with the direct call
the Beamtalk side compiles to.

**One harness, one node.** The Beamtalk rows are called as
`'class_<selector>'(VbBench, N, Ctx)`, with `VbBench`'s class reference as `ClassSelf`
(BT-4301): `VbBench` is stateless, so its
class methods run in the calling process. Each measurement runs in a fresh
worker process, which after a warm-up runs `Fun(N)` twice: a *timed pass*
with nothing traced, then a *counting pass*, around which a controller
process snapshots every process in the node and traces every process's
garbage collections (an OTP 28 trace session). So:

- **reductions/op** is the sum over all processes of the `reductions` delta,
  divided by N. Work done for the operation in another process (an actor, a
  GenServer, a class process) counts.
- **words/op** is heap words allocated, divided by N: for each process, the
  growth of `heap_size + mbuf_size` between consecutive GCs inside the window,
  plus the growth since the last one. This counts young-heap and heap-fragment
  allocation in every process. Off-heap binaries and ETS are not included.
  Allocations of known size come out exact: `{:ok, x}` is 3 words,
  `Enum.map` over 100 elements is 200 (one cons cell each).
- **ns/op** is the worker's wall time for the timed pass, divided by N.
  The time comes from a separate, untraced pass because the GC trace slows
  what it watches, and unevenly: every process started under it inherits the
  trace and every GC sends a message, so on row 16a it slowed the Beamtalk
  side about 3x and the Elixir side 1.3x. Before this split, ns/op was taken
  under the trace; time ratios in older files under `results/` are traced
  figures, and for process-start rows they overstate the gap.

The controller, the GC tracer and `erts_trace_cleaner` are excluded.
Reductions and words are deterministic: they are identical across rounds and
across runs to the first decimal place, and do not depend on load. Lead with
them. Time is the median of the rounds and is noisy on this machine. Note that
reductions count function calls, not BIF work: a `maps:put/3` or
`binary_to_list/1` is nearly free in reductions but not in time or words (rows
6b and 10e).

**Rounds.** A warm-up of min(N, 2000) operations, then N (5,000 to 200,000 by
row cost) for the timed pass and N again for the counting pass, per
measurement, 9 rounds, interleaved, with the order of the two
sides alternating by round and by row.

**Diagnosis.** `run.sh profile` counts calls to every function in every loaded
module (call_count tracing, all processes) over 2,000 operations and prints the
functions called at least 0.5 times per operation (`results/profile.md`). The
Core Erlang the compiler kept is in `beamtalk/_build/dev/ebin/*.core`.

**Machine and load.** Apple M5 Max, 18 cores (18 schedulers), 64 GB, macOS
(Darwin 25.6), OTP 28 (erts 16.4), Elixir 1.20.1. Beamtalk at `dc216bf52`
(main, after BT-4053, BT-4064 and BT-4066), the installed `dist/` build. The
machine was shared with other builds and agents: load average 26.7 at the
start of the run, 19.6 at the end (1-minute), and between 26 and 59 during the
PR runs. Ratios of ns are indicative only. The reduction and word columns are
not affected.

## Results

Main at `dc216bf52`, 9 rounds (`results/bench.md`). This table predates
the "Elixir side" column: every row in it compares with the Elixir
equivalent except `0b`, whose Elixir side is the bare loop. BT = Beamtalk, EX =
Elixir; `+red` and `+words` are Beamtalk minus Elixir, per operation; `x`
columns are ratios, `-` where the Elixir figure is under 0.5. For the
collection rows (6b-6e, 11a) one operation is a whole pass over 100 elements.

| Row | Operation | BT ns | BT red | BT words | EX ns | EX red | EX words | ns x | red x | words x | +red | +words | Beamtalk compiles to |
|---|---|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|---|
| 0 | loop overhead (subtracted) | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | letrec loop, last threaded as a loop argument |
| 0b | timesRepeat: whose block assigns nothing | 95.6 | 26.0 | 10.0 | -0.04 | 0.00 | 0.00 | - | - | - | 26.0 | 10.0 | send(N, 'timesRepeat:', [fun]); Integer>>timesRepeat: dispatches ifTrue:ifFalse: per step |
| 1a | getter on a sealed Value: p x / p.x | 158 | 29.0 | 28.0 | 1.68 | 0.00 | 0.00 | 94.1 | - | - | 29.0 | 28.0 | send(P, x, []) -> classify, tagged-map class lookup (ETS + cache), Mod:dispatch/3 |
| 1b | getter on an open Value: p x / p.x | 152 | 29.0 | 28.0 | 1.47 | 0.00 | 0.00 | 103.4 | - | - | 29.0 | 28.0 | send(P, x, []), same path as 1a |
| 1c | method on a sealed Value: p sum / Point.sum(p) | 165 | 29.0 | 28.0 | 1.27 | 2.00 | 0.00 | 130.1 | 14.5 | - | 27.0 | 28.0 | send(P, sum, []), same path as 1a |
| 2a | functional update: p withX: 3 / %{p \| x: 3} | 325 | 30.2 | 34.0 | 31.8 | 0.00 | 6.00 | 10.2 | - | 5.7 | 30.2 | 28.0 | send(P, 'withX:', [3]), same path as 1a + maps:put |
| 2b | construct: VbPoint x: a y: 4 / %Point{x: a, y: 4} | 2790 | 147 | 480 | 32.3 | 0.03 | 6.00 | 86.4 | - | 80.0 | 147 | 474 | whereis_class + class_send: gen_server:call into the VbPoint class process |
| 3a | `class sealed` method, sealed class / Mod.fun(arg) | 0.94 | 2.00 | 0.00 | 0.83 | 2.00 | 0.00 | 1.1 | 1.0 | - | 0.00 | 0.00 | direct call Mod:'class_double:'(nil, 21) |
| 3b | class method, sealed class / Mod.fun(arg) | 2293 | 145 | 444 | 2.89 | 2.00 | 0.00 | 792.6 | 72.4 | - | 143 | 444 | whereis_class + class_send: not `class sealed`, so gen_server:call into the class process |
| 3c | class method, open class / Mod.fun(arg) | 2642 | 146 | 480 | 2.83 | 2.00 | 0.00 | 932.2 | 73.1 | - | 144 | 480 | whereis_class + class_send: gen_server:call into the class process |
| 4a | untyped receiver: o x / o.x | 169 | 29.0 | 28.0 | 1.53 | 0.00 | 0.00 | 110.7 | - | - | 29.0 | 28.0 | send(O, x, []), same path as 1a |
| 4b | untyped receiver: o area / protocol | 165 | 29.0 | 28.0 | 9.06 | 7.00 | 0.00 | 18.2 | 4.1 | - | 22.0 | 28.0 | send(O, area, []), same path as 1a |
| 4c | typed open Value: s area / Square.area(s) | 160 | 29.0 | 28.0 | 1.38 | 2.00 | 0.00 | 116.6 | 14.5 | - | 27.0 | 28.0 | send(S, area, []), same path as 1a |
| 5a | inherited method: s base / defdelegate | 198 | 33.1 | 31.0 | 1.55 | 3.00 | 0.00 | 127.1 | 11.0 | - | 30.1 | 31.0 | send(S, base, []): VbSub:dispatch/3 misses, extensions lookup, VbBase:dispatch/3 |
| 5b | self-send to inherited: s viaSelf / local call | 457 | 61.2 | 59.0 | 1.95 | 4.00 | 0.00 | 234.7 | 15.3 | - | 57.2 | 59.0 | send(S, viaSelf, []), then `self base` is a second full send |
| 5c | runtime-resolved method: s hasField: #v / Map.has_key? | 166 | 29.1 | 28.0 | 12.2 | 0.00 | 0.00 | 13.6 | - | - | 29.0 | 28.0 | send(S, 'hasField:', [v]) -> beamtalk_reflection:has_field/2 |
| 6a | block value: x / fun.(x) | 1.09 | 2.00 | 0.00 | 0.71 | 2.00 | 0.00 | 1.5 | 1.0 | - | 0.00 | 0.00 | is_function(Blk, 1) guard, then apply Blk(41) |
| 6b | do: summing 100 elements / Enum.reduce | 2348 | 303 | 404 | 278 | 303 | 0.00 | 8.4 | 1.0 | - | 0.07 | 404 | lists:foldl over a fun whose accumulator is the bare `sum` (BT-4116, was a state map: 404 words per pass); + with coercion try |
| 6c | do: over 100, no assignment / Enum.each | 342 | 303 | 0.00 | 314 | 303 | 0.00 | 1.1 | 1.0 | - | 0.00 | 0.00 | is_list guard, lists:foreach(fun) |
| 6d | collect: 100 elements / Enum.map | 1345 | 403 | 200 | 1544 | 404 | 200 | 0.9 | 1.0 | 1.0 | -1.00 | 0.00 | is_list guard, lists:map(fun); * with is_number guard |
| 6e | inject:into: 100 elements / Enum.reduce | 230 | 302 | 0.00 | 261 | 303 | 0.00 | 0.9 | 1.0 | - | -1.00 | 0.00 | is_list guard, lists:foldl(fun); + with coercion try |
| 7a | actor sync read: c count / GenServer.call | 3315 | 211 | 312 | 945 | 37.2 | 56.0 | 3.5 | 5.7 | 5.6 | 174 | 256 | send(C, count, []) -> beamtalk_actor:sync_send, gen_server:call + telemetry/trace/ctx hooks both sides |
| 7b | actor state update: c increment / GenServer.call | 3528 | 211 | 318 | 965 | 37.2 | 56.0 | 3.7 | 5.7 | 5.7 | 174 | 262 | as 7a |
| 7c | actor cast: c increment! / GenServer.cast | 2309 | 194 | 242 | 135 | 18.5 | 12.0 | 17.1 | 10.4 | 20.2 | 175 | 230 | beamtalk_message_dispatch:cast -> gen_server:cast + the same hooks |
| 7d | actor method doing self hasField: / GenServer.call | 23170 | 849 | 3265 | 934 | 37.2 | 56.0 | 24.8 | 22.8 | 58.3 | 812 | 3209 | as 7a; in the actor `self hasField:` misses the module and walks the runtime method resolver |
| 8a | on: Error do: without a raise / try-rescue | 991 | 48.3 | 101 | 2.61 | 0.00 | 0.00 | 379.8 | - | - | 48.3 | 101 | `Error` class ref built per entry (whereis_class + module_name gen_server:call), class_vars snapshot, try |
| 8b | on: Error do: with a raise / raise-rescue | 61053 | 2658 | 22383 | 170 | 13.1 | 36.0 | 358.2 | 202.8 | 621.7 | 2645 | 22347 | as 8a + `Error signal:` via the Error class process, which logs an error, rewraps, rebuilds a stack |
| 9a | (Result ok: x) value / {:ok, x} match | 3138 | 216 | 762 | 18.4 | 2.01 | 3.00 | 171.0 | 107.2 | 254.0 | 214 | 759 | class_send(Result, 'ok:') gen_server:call; `value` as a block-or-send case |
| 9b | r isOk / match?({:ok, _}, r) | 181 | 25.1 | 27.0 | 0.17 | 0.00 | 0.00 | - | - | - | 25.1 | 27.0 | send(R, isOk, []), same path as 1a |
| 10a | Dictionary at:put: / Map.put | 89.2 | 18.0 | 10.0 | 41.1 | 1.03 | 6.00 | 2.2 | 17.6 | 1.7 | 17.0 | 4.00 | send(D, 'at:put:', ...) -> Dictionary:dispatch/3 -> maps:put |
| 10b | Dictionary at: / Map.get | 20.2 | 17.0 | 0.00 | 1.56 | 3.00 | 0.00 | 12.9 | 5.7 | - | 14.0 | 0.00 | send(D, 'at:', ...) -> Dictionary:dispatch/3 -> maps:get |
| 10c | List add: (100 elements) / l ++ [x] | 337 | 17.7 | 202 | 316 | 4.69 | 200 | 1.1 | 3.8 | 1.0 | 13.0 | 2.00 | send(L, 'add:', [7]) -> List primitive (++) |
| 10d | List includes: (100 elements) / Enum.member? | 39.5 | 19.0 | 0.00 | 29.7 | 8.00 | 0.00 | 1.3 | 2.4 | - | 11.0 | 0.00 | send(L, 'includes:', [50]) -> List primitive (lists:member) |
| 10e | String ++ / <> | 81.4 | 9.06 | 28.0 | 91.8 | 0.04 | 8.00 | 0.9 | - | 3.5 | 9.03 | 20.0 | is_list guard, iolist_to_binary([binary_to_list(S), binary_to_list("!")]) |
| 11a | 1 to: 100 do: summing / recursive sum | 154 | 102 | 7.00 | 66.3 | 102 | 0.00 | 2.3 | 1.0 | - | 0.03 | 7.00 | letrec loop; + with is_number guard and coercion try |
| 11b | a + 1, a :: Integer / a + 1 | 0.23 | 0.00 | 0.00 | 0.01 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | erlang:'+'(A, 1) |
| 11c | a + 1, a untyped / a + 1 | 1.31 | 0.00 | 0.00 | 0.24 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | is_number guard, erlang:'+' |
| 11d | a > 0 ifTrue: [1] ifFalse: [2] / if | 43.1 | 14.0 | 4.00 | 0.24 | 0.00 | 0.00 | - | - | - | 14.0 | 4.00 | send(Bool, 'ifTrue:ifFalse:', [fun, fun]) -> True:dispatch/3 |
| 12a | p class / p.__struct__ | 323 | 26.2 | 83.0 | 1.48 | 0.00 | 0.00 | 217.6 | - | - | 26.2 | 83.0 | beamtalk_primitive:class_of_object: ETS lookups + list_to_atom per call |
| 12b | p isKindOf: VbPoint / is_struct(p, Point) | 6814 | 415 | 1358 | 11.1 | 0.00 | 0.00 | 611.2 | - | - | 415 | 1358 | class ref built per call (gen_server:call) + send(P, 'isKindOf:') -> includesBehaviour: via class processes |

The `Elixir alternates` and `Raw` sections of `results/bench.md` hold the other
Elixir forms of each row (`Point.x(p)`, a pattern match, `apply/3`, a dynamic
module call, `:lists.foldl`, `Enum.reduce` over a range) and the caller-only
share of each figure.

### What matches or beats Elixir

- **A `class sealed` method on a sealed class (3a)** compiled (in the table
  above) to an unguarded `Mod:'class_double:'(nil, 21)` and cost exactly what
  `Math.double(21)` costs. Since BT-4301 every static class send (3a-3c) is a
  guarded direct call; since BT-4316 its hit path is one `persistent_term`
  read of the call target's key, whose value is the class reference passed as
  `ClassSelf`: see `results/bench-bt4316.md` for the current figures.
  `results/bench-bt4431.md` measures a static site whose key is never
  installed (rows 3g-3j at the time: +21 to +32 reductions on top of the
  `class_send` fallback; 3i and 3j were removed with cross-file extension
  methods, ADR 0152). It also measures `invalidate/1` over a hierarchy: one
  `persistent_term` erase per warmed key, 0.1 to 0.5 ms each here. Since
  BT-4442 a class's targets share one key (an atom whose value maps each
  call-site key to the class reference), so an erase costs at most two
  updates per class: `results/bench-bt4442.md` (50 subclasses × 10 targets,
  103 ms down to 20 ms; rows 3a-3c still 3 reductions).
- **A class-side constant (3k-3m)**, a class method whose whole body is one
  literal (`class protocolError => 1`), answers the literal in place behind
  its own constant-value key (BT-4363, BT-4504): 1 reduction and 0 words for
  an integer, a string or a symbol, against 2 for `Math.protocol_error()`. A
  string's key carries the tagged binary, so its map match costs more time
  than an integer's: `results/bench-bt4504.md`.
- **Blocks (6a)**: `blk value: 41` is an `is_function/2` guard and an `apply`,
  the same as `fun.(41)`.
- **`collect:`, `inject:into:` and a `do:` that assigns nothing (6c-6e)**
  compile to `lists:map/2`, `lists:foldl/3` and `lists:foreach/2` behind an
  `is_list` guard. That matches Elixir in reductions and words and is a little
  faster than `Enum`, which goes through the consolidated `Enumerable`
  protocol first.
- **Typed integer arithmetic (11b)** is a bare `erlang:'+'`. Untyped (11c)
  adds an `is_number` guard, which costs about 1 ns and no reductions.
- **List `add:`/`includes:` and `String ++` (10c-10e)** are within 1.0-1.3x in
  time: the dispatch overhead (11-13 reductions) is small next to the O(n)
  work. String `++` does allocate 3.5x the words (below).
- **A dynamic send against an Elixir protocol (4b)** is the closest fight in
  the dispatch rows: 18x in time, 4x in reductions (29 vs 7). Elixir's
  consolidated protocol is not free either.

## Analysis

The overhead groups into three kinds. Each figure is the per-operation excess
over Elixir from the table.

### 1. Dispatch

- **Every instance-side send to a Value is a full dynamic send, whatever the
  receiver's static type.** `p x` on a sealed Value with a typed receiver
  (1a), on an open Value (1b), on an untyped receiver (4a), a user method on
  a sealed Value (1c), `r isOk` on the sealed `Result` (9b): all compile to
  `beamtalk_message_dispatch:send/3` and all cost the same, +27 to +29
  reductions, +28 words, about 160 ns, about 100x Elixir. The path is 22
  function calls: `classify_receiver`, `beamtalk_primitive:send` → `send_map`
  → `tagged_map_dispatch` → `tagged_class_dispatch`, an `ets:lookup` of the
  class row, a `persistent_term` and `atomics` read for the BT-4064 cache
  generation, `module_loaded` and `function_exported` checks, then
  `Mod:dispatch/3` and finally the method. **Type annotations currently buy
  nothing at a send site.**
- **Inheritance adds a hop (5a)**: the subclass's `dispatch/3` misses, checks
  the extension table, and calls the superclass's `dispatch/3`: +4
  reductions, +3 words on top of 1a.
- **A self-send inside an open Value is a second full send (5b)**: +57
  reductions, +59 words, about 230x.
- **Class-side sends that are not `class sealed` go to the class process
  (3b, 3c, 2b, 9a).** `VbMath double: 21` on a *sealed*, stateless class
  whose method is not declared `class sealed` compiles to
  `whereis_class` + `class_send`; `lookup_direct_call` finds no direct-call
  entry, so it becomes a `gen_server:call` into the class process, which
  installs class variables, seeds a session context, adopts the group leader
  and restores 5 process-dictionary keys around the call: +143 reductions,
  +444 words, 2.3 µs, about 800x. The open class (3c) costs the same. So do
  the keyword constructor of a Value (`VbPoint x: a y: 4`, 2b: +147
  reductions, +474 words) and `Result ok:` (9a: +214 reductions, +759 words).
  Every caller in the node also queues on that one process.
- **Conditionals and counted loops whose blocks assign nothing are sends
  (11d, 0b).** `a > 0 ifTrue: [1] ifFalse: [2]` compiles to
  `send(Bool, 'ifTrue:ifFalse:', [fun, fun])`: two closures, a dispatch to
  `True`, +14 reductions, +4 words, 41 ns against Elixir's 0.2 ns `case`. A
  `timesRepeat:` (or `to:do:`) whose block assigns nothing is a
  `timesRepeat:` send to `Integer`, whose stdlib loop then dispatches
  `ifTrue:ifFalse:` per step: +26 reductions and +10 words *per iteration*.
  Only the forms that thread a local are inlined.
- **Class objects are rebuilt per use (12a, 12b, 8a).** `p class` makes 2
  `list_to_atom` calls and ETS reads per call: +26 reductions, +83 words.
  `p isKindOf: VbPoint` builds the `VbPoint` class object (a
  `gen_server:call` for its module name) and then walks `includesBehaviour:`
  through class processes: +415 reductions, +1,358 words, 6.8 µs, against a
  `is_struct/2` guard.
- **Collection primitives go through dispatch (10a, 10b)**: `d at: #k` is
  +14 reductions for what is one `maps:get` (13x in time).

### 2. Allocation

- **The send path itself allocates 28 words** (1a) on every send, for a getter
  that allocates nothing in Elixir.
- **Local-state threading through maps (6b)**: fixed by BT-4116. A `do:`
  whose block assigns one local now folds it as a bare accumulator: 0 words per
  pass (was 4 per element, 404 per pass) and the same time as `inject:into:`
  (6e). Results: `results/bench-bt4116-{before,after}.md`.
- **Functional update (2a)**: `p withX: 3` is the 28-word send plus the 6-word
  map, against 6.
- **String `++` (10e)** converts both binaries to lists and back
  (`iolist_to_binary([binary_to_list(S), binary_to_list(T)])`): 28 words for
  an 11-byte string, where `<>` allocates 8, and it grows with the string.
- **Closures for non-inlined blocks (11d, 0b)**: 4 words per conditional.

### 3. Runtime machinery

- **Actor sends (7a-7c)**: after BT-4113, about +103 reductions and +89
  words per sync call over `GenServer.call` (was +174 / +256), and +91 / +68
  per cast (was +184 / +230). Of the ~141 reductions, 79 are in the caller
  (Elixir: 17) and about 61 in the actor (Elixir: 21). BT-4113 made the
  `[beamtalk, actor, dispatch, *]` telemetry spans opt-in (the always-on
  aggregates are now recorded directly), passed the actor's class with the
  send instead of scanning the instance registry, propagated only context
  that is present, dropped the liveness pre-check, and made the per-message
  `__local__` strip and pending-action checks O(1) in the common case. What
  remains: the always-on trace-store aggregate update (`record_dispatch`:
  an ETS lookup, three `atomics:add`s, `cas_min`, `cas_max`), the send
  wrapper chain (`sync_send_known` → `sync_send_pid` → `sync_send_remote` →
  `sync_call` → `dispatch_span`), `classify_receiver`'s class-object check
  (`atom_to_binary` + `binary:part` per send), and in the actor `make_self`
  (class name through `class_name_from_mod`), the mailbox-continuation check,
  actor-state install/uninstall, the call-`From` cell, the watch check in
  `notify_state_change`, `encode_reply_for_tagged` and the pending-action
  reads. BT-4265 then took the sync call to 89 reductions / 142 words (+52 /
  +86 over Elixir) and the cast to 68 / 73 (+50 / +61); see the in-flight PR
  list below. What is left after it is in `results/profile-bt4265-after.md`.
- **`self hasField:` inside an actor (7d, BT-4071)**: the selector is not in
  the class module, so it falls through to the runtime method resolver, which
  builds `CompiledMethod`s with xref provenance and copies the xref table: +812
  reductions, +3,209 words on top of the actor call, 23 µs.
- **`on:do:` (8a)** builds the `Error` class object on every entry (a
  `gen_server:call` for its module name) and snapshots class variables: +48
  reductions, +101 words, about 1 µs, for a `try` that costs Elixir nothing.
- **A raise (8b)**: before BT-4115, `Error signal:` was a class send into
  the Error class process, the method raised there, the class process logged
  it with `?LOG_ERROR` (dropped by a domain filter after the event was
  built), the error was relayed back and rewrapped, and building the
  Beamtalk stack frames scanned the whole class table
  (`module_to_class_map/0`, 128 ETS rows) per raise: +2,645 reductions,
  +22,347 words, 61 µs, 360x `raise`/`rescue`. BT-4115 removed all three: a
  class-literal `Error signal:` calls its caller-safe primitive
  (`beamtalk_exception_handler:class_signal_message/2`) in the caller, a
  `signal:` relayed out of a class method is logged at debug level (a raw
  Erlang crash there still logs at error, with its stacktrace), and the stack
  frames are built only when `e stackTrace` reads them. A raise now costs
  about 123 reductions and 171 words per operation (8b, 7 rounds,
  `results/bench-bt4115-after.md`),
  most of it wrapping the caught error and matching it against the handler's
  class. BT-4270 put that caller-side raise behind a run-time key (one
  `persistent_term` read, ADR 0142 §2), so a later `class signal:` override
  is honoured: 8b is 89 reductions and 141 words per operation against 86 and
  151 on main before it (`results/bench-bt4270.md`; the words fell because
  stripping `' class'` from a class tag no longer builds lists).

### What real traffic pays for (Catalina and Buccaneer profiles)

A row's ratio says what one operation costs; it does not say how often a
program does it. `results/profile-real-workloads.md` counts each mechanism per
operation in real traffic (Catalina echo and connection churn, Buccaneer
HTTP/1.1 GET and h2 streams, main at `ff4e28688`). Ranked by what they cost
there:

| # | Mechanism | Per operation | Rows | Status |
|---|---|---|---|---|
| 1 | A send inside an actor goes through `self_dispatch_cell` and the state cell (about 100 ns, row 7f against 7a); when the method is inherited, the subclass's default arm adds about 11 calls and 57 ns more (row 7e against 7f): a cached verdict, an export probe, and supervisor and print-override checks | 6 (echo), 7 (HTTP/1), 20 (h2 stream), 27 (churn) self-sends, of which 6, 6, 8.8 and 29 inherited; the whole chain is the largest runtime cost by traced own time in every row (about 13% on h2) | 7e, 7f | the cell: BT-5983 (closed, ADR 0156 keeps it); the inherited checks: BT-6385 (closed: about 0.15 µs per operation to gain) |
| 2 | FFI calls through the coercion proxy, with string unwrapping on the way in and out | 27 calls and 102 unwraps per HTTP/1 request; `beamtalk_erlang_proxy` is the largest runtime module there (9.8% of own time) | 13a-13e | BT-4986: a spike to measure the per-request gain, then a language decision on which untyped arguments may skip the proxy |
| 3 | Class-side guard checks (`body_route`, `direct_call_ok`, `shadow_free`, `class_self_direct_ok`) and the `persistent_term` reads behind them | about 110 checks and 132 reads per HTTP/1 request, 344 and 279 per h2 stream; 4-6% of own time | 3a-3c | BT-5268, deferred (about 10-20 ns per send against an XL design) |
| 4 | Every committed actor state map is walked for `__local__` temporaries, converting each key atom to a binary | once per message, 12-76 keys; the top runtime function by own time in Catalina churn (3.8%) and third in echo (4.7%) | 7a-7g | BT-6386 (about 0.4 µs per message at 13 keys) |
| 5 | Primitive sends through generated stdlib dispatch (`Tuple at:`, `Dictionary`, `Integer`) on untyped receivers | 39 tuple sends per HTTP/1 request; about 180 per h2 stream | 14a, 10a, 10b | |
| 6 | Actor start and stop (lifecycle announcements, trace store, state setup) | once per connection in Catalina churn; not on Buccaneer's path, whose h2 streams are bare processes | 16a-16d | BT-4932, deferred |

Lower than the rows suggest: Value construction (1-15 constructor calls per
operation, against 11-44x per call in 2b and 2e) and `isKindOf:` (0-6 per
operation). Functional copies (`with<Field>:`, row 2a) are frequent (30 per
HTTP/1 request, 85 per h2 stream) but already cheaper than Elixir's map update.

**Structural vs fixable.** Structural: a sync actor send cannot be cheaper
than a `gen_server:call` (37 reductions, 56 words); a send to an open class
must check the receiver's class at run time (a guard, not a lookup); a non-local `^`
is a throw. Everything else measured here is fixable without changing the
language: it is either a send the compiler could resolve, a hook that could be
off, or a value rebuilt on every use.

## Effect of the in-flight PRs

Measured by building each PR (`BEAMTALK=<worktree>/target/debug/beamtalk`,
7 rounds; `results/bench-pr4504.md`, `results/bench-pr4503.md`,
`results/bench-pr4530.md`). Reductions and words per operation, Beamtalk
side, main → PR. Rows not listed did not move.

| Row | Main | #4504 (BT-4065) | #4503 (BT-4071) |
|---|---|---|---|
| 8a `on: Error do:` without a raise | 48.3 red / 101 w | **21.1 / 21** | 48.3 / 101 |
| 9a `(Result ok: x) value` | 216 / 762 | **68.2 / 76** | 218 / 772 |
| 12b `isKindOf:` | 415 / 1,358 | **118 / 194** | 412 / 1,368 |
| 12a `p class` | 26.2 / 83 | 25.2 / **44** | 26.2 / 83 |
| 2b `VbPoint x: a y: 4` | 147 / 480 | 143 / 371 | 148 / 494 |
| 3b, 3c class method, not `class sealed` | 145 / 444, 146 / 480 | 144 / 337, 144 / 366 | unchanged |
| 7d actor `self hasField:` | 849 / 3,265 | 819 / 2,760 | **265 / 430** |

- **BT-4065 (#4504)** removes the class-process round trip from class
  objects, `isKindOf:` and `Result ok:`, as it says. `Result ok:` is now a
  direct call; what is left of 9a is the `value` send (+25 reductions, the 9b
  path) plus the class-object build. `isKindOf:` is still a dynamic send
  plus a cached hierarchy check, 118 reductions against Elixir's 0. It does
  not cover user Value keyword constructors (2b) or class methods that are not
  `class sealed` (3b, 3c): those still `gen_server:call` the class process,
  only a little cheaper.
- **BT-4071 (#4503)** cuts `self hasField:` in an actor from +812 to +228
  reductions and from +3,209 to +374 words over a plain actor call. The rest
  is the runtime method walk, which a compiled `hasField:` would avoid.
- **BT-4069 (#4530)** compiles sends to a sealed-Value-typed receiver to a
  tag-guarded direct `Mod:dispatch/3` (byte-identical dynamic send on
  mismatch). Moved rows, main → PR, Beamtalk side (7 rounds,
  `results/bench-pr4530.md`): 1a sealed getter 29.1 red / 28 w → **3.00 / 0**
  (191 ns → 3.6 ns);
  1c sealed method 29.1 / 28 → **3.00 / 0**; 9b `isOk` 25.1 / 27 →
  **3.00 / 0**; 2a `withX:` 30.2 / 34 → **4.01 / 6** (the 6 words are
  Elixir's too — the `maps:put` result, not the send). Unmoved as designed:
  1b, 4a–4c, 5a, 5b (open or untyped receivers stay dynamic); 10a, 10b
  (`at:`/`at:put:` are dict intrinsics claimed before dispatch selection, and
  Dictionary instances are untagged maps the guard could never match); 9a's
  `value` (the block-or-send handler owns the `value` selector).
- **BT-4153** adds rows 13a–13d (FFI call overhead vs raw `apply/3`) and a
  fast path: result-shape-first coercion plus a compiler-precomputed
  `stock`/`beamtalk` mode, so the per-call `atom_to_list` and prefix scans
  are gone (7 rounds, `results/bench-bt4153-before.md`,
  `results/bench-bt4153-after.md`). Beamtalk side, before → after: 13a
  integer result 16.1 red / 14 w → **7.01 / 2** (111 ns → 29.5 ns); 13b
  caller-typed binary 16.1 / 17 → **7.03 / 5**; 13c `{ok, V}` 19.2 / 25 →
  **13.1 / 17**; 13d bare `ok` 19.2 / 23 → **10.0 / 7**. The `Result` wrap on
  13c/13d stays — it is mandatory semantics, still applied on the slow path.
  Non-FFI rows match the same base run-for-run; multi-process rows (3b, 3c,
  7a, 7b, 8b) wobble a few words between run configurations with or without
  this change.
- **BT-4221 (#4649)** adds row 12c (`s isKindOf: String`, a built-in class)
  and memoises the `isKindOf:` decision for instance receivers under
  `{is_kind_of, Class, Behaviour}` in the derived cache (7 rounds, idle
  machine, `results/bench-bt4221-before.md`, `results/bench-bt4221-after.md`).
  Beamtalk side, before → after: 12b 74.1 red / 108 w → **52.2 / 67**;
  12c 93.1 / 111 → **71.2 / 70**. Time barely moves (12c 2.95 µs → 2.82 µs,
  within noise): what is left is not the decision but the `String` class
  reference built per use and the inherited-method walk to `Object>>isKindOf:`
  (BT-4260).
- **BT-4115 (#4654)** moves a class-literal `Error signal:` out of the Error
  class process into the caller, stops logging a relayed signal at error
  level, and builds the stack frames only when `e stackTrace` reads them
  (7 rounds, idle machine, `results/bench-bt4115-before.md` = main c5b7f23,
  `results/bench-bt4115-after.md` = the #4654 branch). Beamtalk side, before →
  after: 8b with a raise 2425 red / 22,970 w / 183 µs → **123 / 171 /
  5.0 µs** (Elixir 13.1 / 36 / 0.6 µs). 8a without a raise is unchanged at
  21.1 / 21.
- **BT-6688** memoises the `on:do:` class match in the derived cache and copies
  the caught stacktrace only when a frame holds arguments (7 rounds,
  `results/bench-bt6688-before.md`, `results/bench-bt6688-after.md`). Beamtalk
  side, before → after: 8b with a raise 69 calls / 107 red / 836 w / 3.2 µs →
  **25 / 35 / 148 / 1.0 µs** (Elixir 11 / 13.1 / 36 / 0.2 µs on that machine).
  8a without a raise is unchanged.
- **BT-4113 (#4656)** makes the actor dispatch telemetry events opt-in
  (the always-on `{Class, Selector}` aggregates are recorded directly), passes
  the class with the send, drops the liveness pre-check and empty context
  propagation, and skips the receiver's `__local__` key scan when the
  committed state holds exactly the declared keys (7 rounds, idle machine,
  before = main c5b7f23, after = this branch at 487fb54;
  `results/bench-bt4113-before.md`, `results/bench-bt4113-after.md`).
  Beamtalk side, before → after: 7a 226 red / 311 w / 10.5 µs →
  **140 / 149 / 5.3 µs**; 7b 226 / 317 / 12.7 µs → **140 / 155 / 4.1 µs**;
  7c 199 / 239 / 8.5 µs → **110 / 76 / 1.8 µs**; 7d 283 / 388 / 14.9 µs →
  **196 / 226 / 4.8 µs** (Elixir `GenServer.call` 37.1 / 56 / ~2.5 µs, cast
  18.6 / 12). The review fix that makes the state guard match every declared
  key, not just the count, leaves the reductions where they were (140, 140,
  110, 196–198 in single-round reruns); words stay within the few-word
  run-to-run wobble of these multi-process rows. What remains, about 100
  reductions over Elixir per call, is `make_self` per message, the
  `classify_receiver` class-object check, the send wrapper chain, the
  always-on aggregate atomics and the mailbox/`From`/watch/reply checks
  (BT-4265).
- **BT-4265** removes most of what BT-4113 left on the actor send path
  without changing behaviour: the per-send helpers in the caller
  (`classify_receiver`, the `sync_send_remote`/`resolve_class`/context/
  call-stack/`wire_sync_call` chain, `dispatch_span`'s events-off path, the
  aggregate's slot lookup and sample) are inlined; the aggregate's min/max
  CAS loops are entered only when a sample moves a bound; the class-object
  test is one `atom_to_binary` and a guard; and in the actor the generated
  `safe_dispatch/3` builds `Self` from the class and module codegen knows
  (no `make_self`/`class_of`/`function_exported`/`class_name()`), an
  ordinary selector passes the mailbox-continuation check from a guard, and
  an unchanged state skips the watch lookup (3 rounds before, 7 after, the
  dev build, an idle 4-scheduler Linux container;
  `results/bench-bt4265-before.md` = main 9f59cb5,
  `results/bench-bt4265-after.md` = this branch; profiles in
  `results/profile-bt4265-{before,after}.md`). Beamtalk side, before →
  after: 7a 140 red / 149 w → **89 / 142**; 7b 140 / 155 → **92 / 148**;
  7c 110 / 80 → **68 / 73**; 7d 193 / 226 → **142 / 219** (Elixir
  `GenServer.call` 37 / 56, cast 18.4 / 12). Calls per op: 96 → 63 (sync),
  81 → 55 (cast). What remains is the gen_server round trip itself, the
  always-on aggregate (an ETS read, three `atomics:add`s and two
  `atomics:get`s), the actor-state/`From`/pending-action process-dictionary
  cells and the receiver's context restore.
- **BT-4281** adds row 2c (`VbPoint new: #{#x => a, #y => 4}` against
  `struct!(Point, %{x: a, y: 4})`) and memoises each class's declared-field
  set, which `new:`/`spawnWith:` check an initialiser map against
  (`check_init_args/5`, BT-4030), under `{declared_fields, Class}` in the
  derived cache. Before, every construction walked VbPoint → Value → Object →
  ProtoObject, reading each level's metadata row and `__beamtalk_meta/0`
  (9 rounds each, the dev build, a shared 4-scheduler Linux container at load
  average 13 to 16, so compare ns only within one run;
  `results/bench-bt4281-{before,after}.md`, profiles in
  `results/profile-bt4281-{before,after}.md`). Beamtalk side, before →
  after: 2c 146 red / 175 w / 7.0 µs → **37.1 / 130 / 1.7 µs** (Elixir
  26.0 / 36). Calls per op: 95 → 27; `own_declared_fields/1`,
  `declared_fields_walk/3`, `read_meta_detailed/1` and `lookup_superclass/1`
  (4 each before) no longer appear. Row 2b is unchanged (7.05 red / 11 w).
- **BT-4397** checked row 14a (typed `Tuple at:`) against its target of
  within 10% of 1a. It is at 3.00 reductions, the same as 1a, because
  BT-4400 inlined the in-range read inside `Tuple>>at:`
  (`results/bench-bt4397.md`). A prototype went further. For a built-in's
  own `@primitive` method, it called the method function directly instead of
  `dispatch/3`, saving one reduction on 10a, 10b, 10d and 14a, and 4 words
  on 10a. It was not merged: `removeSelector:` and live patches recompile a
  stdlib module in place, which breaks ADR 0025 amendment §2 (follow-up
  BT-4481).
