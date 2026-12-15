# Did the December fast paths pay for themselves? (BT-6323)

Report only. Nothing was removed, and no benchmark was added or changed. Every number below was
measured on a cloud container (see [Machine](#machine-and-how-much-to-trust-it)); wall times there
are noisy, so each verdict says which signal it rests on.

## Verdict

| fast path | commit | verdict | figure |
|---|---|---|---|
| Plain-constructor verdict, `Foo new` / `new:` skip metadata walk (BT-5986) | `74127502e` | **paid off** | gof-patterns, disabled: reductions 65.1M → 106.5M (+64%), wall median 679 → 1387 ms (15 runs, ranges do not overlap). Includes BT-6058, which sits on top of it |
| Derived-cache warm tier, `persistent_term` read instead of ETS (BT-5987) | `74127502e` | **paid off** | disabled: gof-patterns wall 560 → 763 ms (+36%), reductions +11%; sicp 1207 → 1391 ms (+15%), reductions +6%; bank reductions +6.5%, wall not resolvable |
| Skip `check_init_args` on literal-key `self new:` (BT-6058) | `d77c02ce8` | **paid off, one workload** | gof-patterns, disabled: reductions 65.1M → 87.1M (+34%), wall median 679 → 946 ms. sicp and bank instantiate little: no effect |
| Warm-tier promotion moved to a worker process (BT-6104) | `359b6cc09` | **cannot be isolated by these benchmarks** | It fixes a dispatch stall after a class load (a latency bug), not throughput. Not a fast path, and not measurable here |
| Memoised `function_exported` answer on warm Value sends (BT-5988) | `2d441b632` | **paid off, small** | untyped getter `o x` (dispatch-overhead row p3): 96 → 116 ns and 9 → 11 reductions when disabled (+20%). gof-patterns reductions +4.3% when disabled. Wall in real programs: not resolvable |
| Tracing aggregates off by default, one flag read on the send path (BT-5984) | `298ac4394` | **paid off** | stats on vs off: reductions bank 44.1M → 39.0M (−12%), otp-tree 26.0M → 23.1M (−11%), sicp 53.7M → 50.3M (−6%); an actor sync call 47.3 → 33.3 reductions (−30%); bank wall medians 1855 → 1489 ms with stats on (+25%, but the ranges overlap, so wall is not resolvable) |
| `record_lifecycle/4` early return when stats and tracing are off (BT-6091) | `45df8a368` | **no measurable effect on wall time** | disabled: bank reductions 38.96M → 40.04M (+2.8%); bank wall 1489 → 1475 ms. Isolated on current main, still nothing. Removal deletes the lines listed [below](#lines-a-removal-would-delete) |
| Sealed self-send direct call in cell mode (BT-5994) | `69ca9b8d4` | **cannot be isolated by these benchmarks** | No workload or benchmark in the suite has a sealed actor that self-sends: no compiled workload beam references `sealed_self_reply`, and the vs-elixir actor fixture `VbCounter` is open. The PR's own micro-benchmark (242.7 → 175.3 ms) was not re-run |

One thing to look at that is not a verdict: vs-elixir row 2e (keyword construct of an indirect user
Value) is **slower in ns at main (≈880 ns) than at `1a97250` (≈640 ns)** while using fewer
reductions (15.2 against 24.1) and fewer words (29 against 45). The fast paths still beat their own
disabled states on that row (see [vs-elixir](#vs-elixir)), so this is not them failing; something
else on that path got slower. It was not investigated.

## What was added

Range `1a97250` (2026-12-08, BT-5900) to `4cab57e` (2026-12-14), 290 commits. Fast paths are the
commits that say so. Lines are `git show --numstat` over non-test, non-doc files (`src/`, `include/`,
codegen), added and removed.

| commit | issue | what | files | lines |
|---|---|---|---|---|
| `2d441b632` | BT-5988 | per-process memo of the `function_exported(Module, dispatch, 3)` answer, keyed by class and cache generation | `beamtalk_primitive.erl`, `beamtalk_class_derived_cache.erl`, `beamtalk_behaviour_intrinsics.erl` | +69 −7 |
| `74127502e` | BT-5986, BT-5987 | `plain_constructor/1` verdict and the `new/0,1` direct call; `persistent_term` warm tier in the derived cache | `beamtalk_class_instantiation.erl`, `beamtalk_class_derived_cache.erl`, `.hrl`, `beamtalk_class_dispatch.erl` | +342 −36 |
| `359b6cc09` | BT-6104 | warm-tier promotion by a short-lived process (fix for a stall the tier introduced) | `beamtalk_class_derived_cache.erl`, `.hrl` | +84 −6 |
| `d77c02ce8` | BT-6058 | `declared_fast/2` verdict, `class_self_new_declared/3`, generated `__new_unchecked/1` | `beamtalk_class_instantiation.erl`, codegen `spawn.rs`, `value_accessors.rs`, `value_type_codegen/mod.rs` | +259 −26 |
| `298ac4394` | BT-5984 | `stats_enabled/0` flag read on the send path, off by default; with the `enableStats` / `disableStats` surface (REPL, MCP, `tracing.bt`) | `beamtalk_trace_store.erl`, `beamtalk_telemetry.erl`, `beamtalk_tracing.erl`, MCP, REPL protocol, `tracing.bt` | +345 −48 |
| `45df8a368` | BT-6091 | `record_lifecycle/4` early return; stats flag in `code_change/3` | `beamtalk_trace_store.erl`, `beamtalk_telemetry.erl` | +56 −23 |
| `69ca9b8d4` | BT-5994 | sealed actor self-send calls `__sealed_<selector>` directly in cell mode | codegen `self_dispatch.rs`, `mod.rs`; `beamtalk_actor_send.erl` | +188 −7 |

The instantiation and cache group sums to +754 −82 (the issue says about 490); the tracing group to
+401 −71 (the issue says about 580). I could not reproduce either figure from the commit list. The
difference is probably what is counted: the tracing group above includes the MCP, REPL and
`tracing.bt` surface that is not a fast path, and the totals above leave out tests. The per-commit
numbers are the ones to use.

### Profile share each one claimed

From each commit's own description. The shares are eprof own time (a ranking, not a prediction of
saving, as `profiling-real-programs.md` says).

| issue | claimed share (from BT-3695 profile) | what the commit reported after |
|---|---|---|
| BT-5988 | `beamtalk_primitive` 20.4% of gof-patterns, 9.1% of sicp; 1.0M `function_exported` calls | 20.5% → 17.8%; `function_exported` calls 1,006,208 → 661,208; gof reductions −5.3%; wall "not improved measurably" |
| BT-5986 | `beamtalk_class_instantiation` 12.7% of gof-patterns | 13.3% → 10.7% (target < 5%: not met); gof wall 802 → 680 ms |
| BT-5987 | `derived_cache` 5.7% gof-patterns, 3.9% sicp, 2.7% bank | gof/sicp/bank 6.0/4.5/3.7% → 4.5/4.5/2.7% |
| BT-6058 | instantiation 11.3% | 11.3% → 5.2% (target < 5%: not met); gof wall 944 → 736 ms; `check_init_args` calls 165,002 → 2 |
| BT-5984 | `trace_store` + `telemetry` 7.0% bank, 6.9% otp-tree | 7.2% → 3.8% (bank), 4.3% → 1.9% (sicp); reductions −7.0% bank, −4.4% sicp; wall "within spread" |
| BT-6091 | residual tracing 3.9% bank | 3.9% → 3.2%; reductions −1.2%; "no wall-time gain is claimed" |
| BT-5994 | none (restores a path cell mode dropped) | micro-benchmark only: 242.7 → 175.3 ms for 1.6M self-sends |

## Machine and how much to trust it

| | |
|---|---|
| Machine | cloud container (Firecracker VM, Linux 6.18), 4 vCPU Intel Xeon @ 2.30 GHz, 15 GiB RAM, x86_64. `nproc` = 4 |
| Toolchain | Erlang/OTP 28.5 (erts 16.4), Elixir 1.20.1, `cargo build --release` for both compilers |
| Load | idle apart from the measurement; load average 0.1 to 1.2 between runs |
| Noise | **high.** Run-to-run spread (max − min over median) is 20% to 70% for the same binary. The container is shared and was not pinned. Differences under about 30% in wall time are not resolvable with 7 runs |

So the verdicts lean on two signals:

- **Reductions** are deterministic to within 0.1% run to run and are the signal to trust. They do not
  show what a call costs, only how many reductions it burns: a `persistent_term` read or a GC is cheap or
  costly in ways reductions do not capture, so a fast path that swaps one kind of work for another can
  look better or worse in reductions than in time.
- **Wall time**, quoted as median (min–max). A claim that rests on wall time alone says so.

The base commit has no `--optimize` flag (BT-6099 added it later), and builds with every `erlc` pass by
default; current main is built with `--optimize` for the same passes. Both sides therefore run the
same optimisation level (profiling-real-programs.md, "Benchmarks and profiling need the optimised
profile").

## Method

Two trees: `1a97250` and `origin/main` at `d0b594874` (the compiler, runtime and stdlib built from each,
in separate `git worktree`s; nothing was installed over a user binary). The BT-3695 harness
(`runtime/perf/real_programs`) does not exist at `1a97250`, so main's copy was placed in the base tree
(untracked), with `--optimize` dropped from its three build scripts. The workloads' own sources
(`examples/*`, the BUnit slice) come from each tree.

Each workload is measured by `profile.escript wall`: no profiler attached, warm-up first, then one timed
run. Runs are interleaved (every workload, tree A then tree B, repeated) so that drift in the
container's speed hits both sides.

Disabling a fast path on main: a local patch to one `.erl` file, compiled into a copy of
`runtime/` (`variants/<name>/`), measured with the same workload beams. The patches are in
[Appendix B](#appendix-b-the-disable-patches). Nothing was committed to the runtime.

### Commands

```bash
# 0. Two trees (the clone is shallow by default: `git fetch --unshallow origin` first)
git worktree add /tmp/bt6323/base 1a97250
git worktree add /tmp/bt6323/main origin/main            # d0b594874
mise trust /tmp/bt6323/base/mise.toml; mise trust /tmp/bt6323/main/mise.toml   # identical, harmless file
cp -R /tmp/bt6323/main/runtime/perf/real_programs /tmp/bt6323/base/runtime/perf/
sed -i 's/ --optimize//' /tmp/bt6323/base/runtime/perf/real_programs/build*.sh

# 1. Build each tree
for t in base main; do
  (cd /tmp/bt6323/$t && cargo build --release -p beamtalk-cli &&
   (cd runtime && rebar3 compile) && target/release/beamtalk build-stdlib --quiet)
done

# 2. Build the workloads once per tree (Appendix A: buildall.sh), then interleaved wall runs
./buildall.sh /tmp/bt6323/base out-base
./buildall.sh /tmp/bt6323/main out-main
./wall.sh 7  res-a base:base main:main                    # base vs main, 7 runs each
python3 -I summ.py res-a base main

# 3. Disable one fast path on main (Appendix B), rebuild runtime in the copy, compare
for v in noPlain noDeclared noWarm noValueMemo noLifecycleEarly; do
  cp -a /tmp/bt6323/main/runtime variants/$v/runtime       # then apply patch, `cd variants/$v/runtime && rebar3 compile`
  ln -sfn out-main out-$v
done
WLS="gof-patterns sicp" ./wall.sh 15 res-c main:main variants/noPlain:noPlain \
  variants/noDeclared:noDeclared variants/noWarm:noWarm variants/noValueMemo:noValueMemo
WLS="bank otp-tree"     ./wall.sh 15 res-d main:main variants/noLifecycleEarly:noLifecycleEarly \
  main:statsOn variants/noValueMemo:noValueMemo
# "statsOn" is main with PERF_TRACING_STATS=1, the harness switch added by BT-5984 (wall.sh sets it)

# 4. The Justfile benches
BEAMTALK=/tmp/bt6323/$t/target/release/beamtalk $t/benchmarks/vs-elixir/run.sh bench 7     # just bench-vs-elixir
BEAMTALK=/tmp/bt6323/$t/target/release/beamtalk $t/benchmarks/dispatch-overhead/run.sh time 7   # just bench-dispatch time
# a disabled variant in the dispatch/vs-elixir benches: copy its beam(s) over main's
#   runtime/_build/default/lib/beamtalk_runtime/ebin/ for the run, then restore them

# 5. scripts/bench-compilation.sh (hard-codes target/debug/beamtalk; a symlink to the release binary was used)
mkdir -p $t/target/debug && ln -sf $PWD/$t/target/release/beamtalk $t/target/debug/beamtalk
(cd $t && bash scripts/bench-compilation.sh --iterations 20)
```

## Results

### Base against main: the real-program workloads

7 interleaved runs each. Wall ms: median (min–max), spread. Reductions in millions, median.

| workload | `1a97250` wall | main wall | reductions base / main |
|---|---|---|---|
| bank | **1451** (1280–1618), 23% | **1212** (1103–1602), 41% | 42.77 / 38.98 (−9%) |
| chat-room | **424** (384–464), 19% | **410** (384–747), 89% | 7.01 / 6.87 (−2%) |
| otp-tree | **1037** (957–1250), 28% | **957** (807–1135), 34% | 26.68 / 23.16 (−13%) |
| gof-patterns | **1097** (994–1516), 48% | **612** (517–711), 32% | 102.43 / 65.10 (−36%) |
| sicp | **1556** (1420–2003), 37% | **1174** (1077–1310), 20% | 54.49 / 50.32 (−8%) |

Only gof-patterns moves outside the noise on wall time (the ranges do not overlap: 44% less). The
other four go the right way in reductions and median wall, with overlapping ranges.
`bunit-collections` is left out: the test files it runs changed between the two commits (`array_test.bt`
lost 15 lines, `collections_test.bt` gained 2), so the two sides run different tests (reductions 45.0M and
57.0M) and the comparison says nothing about the runtime.

Everything between the two commits is in this comparison, not only the fast paths (cell mode work,
codegen changes, the stdlib). It shows the total, not the share of any one change. The next table
isolates them.

### Each fast path disabled on main

Same tree, one patch at a time. Medians of 15 runs (gof-patterns, sicp, bank, otp-tree) of the
unprofiled wall time, with min–max; reductions are the median over 7 or 15 runs.

| workload | main | no `plain_constructor` (BT-5986, also takes BT-6058 with it) | no `declared_fast` (BT-6058 only) | no warm tier (BT-5987) | no value-dispatch memo (BT-5988) |
|---|---|---|---|---|---|
| gof-patterns wall | **679** (519–892) | **1387** (1092–1810) | **946** (728–1368) | **763**\* (706–1091) | **755** (560–1080) |
| gof-patterns reductions | 65.10M | 106.47M (+64%) | 87.12M (+34%) | 72.40M (+11%) | 67.90M (+4.3%) |
| sicp wall | **1246** (1084–1653) | **1210** (1022–1544) | **1269** (1094–1514) | **1391**\* (1249–1918) | **1304** (1052–1674) |
| sicp reductions | 50.34M | 50.34M | 50.31M | 53.58M (+6.4%) | 50.49M (+0.3%) |
| bank reductions | 38.96M | 38.96M | 38.96M | 41.50M (+6.5%) | 38.98M |

\* From the second set of 15 runs (`res-f`), compared against main's own 15 runs in that set (gof-patterns
560, sicp 1207, bank 1384; bank no-warm 1434). The other columns are from `res-c`, which has its own main
control (the 679 above).

Reading it:

- **BT-5986 and BT-6058 matter in gof-patterns, which instantiates 165,000 objects, and nowhere else.**
  sicp and bank instantiate little and show no change.
- **BT-5986 alone** is the difference between the second and third columns: +19.4M reductions
  (87.1M → 106.5M), and 946 → 1387 ms.
- **The warm tier** costs +11% reductions on gof-patterns and about +6% on sicp and bank, and +36% wall on
  gof-patterns (the min of the disabled runs, 706, is above the median of main's, 560, and below
  its max, 792, so the ranges do overlap in the tails). On sicp it is +15% wall, ranges overlapping.
  bank wall is not resolvable (1384 against 1434).
- **A first attempt at the no-warm patch was wrong and is not used.** It made `store_warm/4` a no-op
  but left the promotion trigger in place, so every hot fetch spawned a promotion process. It gave
  sicp 1246 → 2221 ms and bank reductions +46%, which were measuring the spawns. The patch in
  Appendix B stops the promotion trigger instead.
- **The value-dispatch memo** is +4.3% reductions on gof-patterns. The wall difference (679 → 755 ms)
  is inside the spread; do not read it as an effect.

### Tracing (BT-5984, BT-6091)

BT-5984's flag is switched back on with `PERF_TRACING_STATS=1` (the harness hook that commit added, which
sets `{beamtalk_runtime, tracing_stats, true}`). That is the same recording path that was always on
before BT-5984; it is not the pre-BT-5984 binary.

| workload | main (stats off) wall | stats on wall | reductions off / on | no early return in `record_lifecycle` wall | reductions |
|---|---|---|---|---|---|
| bank | **1489** (1024–1797) | **1855** (1350–2081) | 38.96M / 44.09M (+13%) | **1475** (1178–1753) | 40.04M (+2.8%) |
| otp-tree | **993** (788–1247) | **1092** (983–1402) | 23.09M / 26.00M (+13%) | **1089** (809–1251) | 23.16M (+0.3%) |
| sicp | 1240 (1055–1456) | 1538 (1167–1629) | 50.32M / 53.68M (+6.7%) | 1346 (1130–1819) | 50.49M |

bank and otp-tree are 15 runs, sicp 7. `dispatch-overhead` row p7 (actor sync call, 7 runs): **33.3
reductions per call with stats off, 47.3 with them on**. Its ns per call, 2074 and 2379 in two runs on main
and 2732 with stats on, overlap (the two main runs differ by 15%).

- **BT-5984 paid off in work done** (−12% reductions in bank, −30% per actor call) and the bank wall
  difference (1489 against 1855 ms medians) is not resolvable: the ranges overlap. otp-tree and sicp go the same way, also with overlapping ranges. The verdict rests on reductions.
- **BT-6091's early return changes bank by 2.7% in reductions and nothing you can see in time.** bank starts
  and stops 30,000 actors per run and the saving is per start or stop, so it cannot be bigger than this
  in any workload in the suite.

### vs-elixir

`just bench-vs-elixir` equivalent, 7 rounds inside each run, run twice per tree (ns per operation, net
of loop; the two runs are shown as a/b). Only rows that moved or that bear on a fast path:

| row | operation | base ns | main ns | base → main reductions, words |
|---|---|---|---|---|
| 2c | `VbPoint new: #{#x => a, #y => 4}` | 2529 / 2357 | 1250 / 1244 | 39.5 → 53.2 red, 65 → 49 words |
| 2e | keyword construct, indirect user Value | 662 / 612 | 901 / 754 | 24.1 → 15.2 red, 45 → 29 words |
| 4a | untyped receiver `o x` | 237 / 214 | 222 / 264 | 10 → 9 red |
| 7a | actor sync read | 3370 / 2699 | 2433 / 2529 | 100 → 88 red, 150 → 127 words |
| 7b | actor state update | 3353 / 3443 | 2506 / 2649 | 103 → 91 red |
| 7c | actor cast | 1464 / 1463 | 995 / 896 | 79.8 → 67.3 red |
| 7e, 7f | actor self-send (open actor) | 3709 / 4996, 3965 / 3309 | 2904 / 3345, 3944 / 3547 | 143 → 147, 108 → 113 red |

Rows 1a–1c (typed Value getter and methods), 3a–3c, 5a–5b, 6x, 8a–8b, 10x, 11x and 13x are unchanged
within the noise, which is what a path that does not touch these fast paths should show. The remaining
rows (15, 16: supervisor and actor start-up) are 25% to 50% faster at main, but the actor start-up
path changed by much more than the tracing flag between the two commits (cell mode and others), so
those are not attributable here.

Disabling a fast path on main and re-running rows 2c and 2e (beams swapped in, then restored; 3 runs
each for 2e, 2 for 2c):

| row | main | no `plain_constructor` | no `declared_fast` | no warm tier |
|---|---|---|---|---|
| 2e ns, reductions | 784–1008 ns, 15.2 red | 2422–2463 ns, 50.5 red | 970–1101 ns, 35.2 red | 1228–1604 ns, 26.2 red |
| 2c ns, reductions | 1092–1311 ns, 53.2 red | 1138–1184 ns, 53.2 red | 1057–1130 ns, 53.2 red | 1390–1608 ns, 70.1 red |

On 2e (a keyword constructor through `new_declared`) all three paths are doing their job, in order:
`plain_constructor` is worth about 1500 ns, `declared_fast` about 100–200 ns, the warm tier about
350–700 ns. Row 2c is `VbPoint new: #{...}` from outside the class, which does not go through
`class_self_new_declared`, so only the warm tier moves it. Its improvement over the base commit
(2529 → 1250 ns) is therefore not from BT-5986 or BT-6058 and was not attributed.

### dispatch-overhead

`just bench-dispatch time 7`, ns / reductions per operation. Base and main are single runs; the
disabled variants are on main.

| row | op | base | main (run 1 / run 2) | stats on | no value memo |
|---|---|---|---|---|---|
| p3 | untyped receiver getter `o x` | 126 / 10 | 96 / 9, 95 / 9 | 108 / 9 | **116 / 11** |
| p7 | actor sync call | 2023 / 46.1 | 2074 / 33.3, 2379 / 33.3 | 2732 / **47.3** | 1549 / 33.3 |
| s4 | actor method `self count` | 2059 / 46.1 | 2056 / 33.3, 2039 / 33.3 | 3053 / 47.3 | 1697 / 33.3 |
| p1, p2, p4–p6, s1–s3, c1–c3, f1–f6 | typed paths, class sends, FFI | | within noise | | |

p3 is the one place the BT-5988 memo is visible by itself: two fewer reductions and about 20 ns. p7 and
s4 show the tracing flag: the extra 14 reductions per call come back when stats are on. (The no-value-memo
column's p7 and s4 times are faster than main's, which is noise at this spread, not an effect of removing
the memo.)

### `scripts/bench-compilation.sh`

This script times the compiler (`beamtalk build` of three files, and `erlc`), not the runtime, so it
cannot see any of the fast paths. It was run for completeness (20 iterations, run twice per tree,
interleaved; its `target/debug/beamtalk` path was pointed at the release binary):

| file | `1a97250` p50 ms (run 1 / run 2) | main p50 ms (run 1 / run 2) |
|---|---|---|
| Counter (minimal) | 800 / 719 | 461 / 508 |
| ChatMember (typical) | 751 / 716 | 495 / 513 |
| ChatRoom (multi-actor) | 760 / 739 | 534 / 511 |

About 35% faster end to end at main, with the BEAM phase (`erlc` alone) roughly unchanged (354–388 ms
against 341–413 ms). The gain is therefore in the Rust side and the CLI start-up, probably BT-5990
(reading the OTP version from disk instead of booting `erl` twice, `11f483243`). That is outside the three
groups in the issue and was not isolated.

**The REPL half of the script does not run, at either commit.** It stops at the auth handshake:
`Version mismatch: client is beamtalk <missing> protocol <missing>, this workspace node is beamtalk
0.9.0-dev+d0b594874 protocol 2.0` (and the same with `0.8.0-dev+1a972506d` at the base commit). The
script's client does not send the version and protocol fields. I did not fix it (report only), so no REPL
expression numbers exist in this report. Worth its own issue.

## Lines a removal would delete

Only one fast path came out as "no measurable effect": the BT-6091 early return. Disabling it on current
main (`noLifecycleEarly`, Appendix B) still shows nothing in wall time, and 2.7% of reductions in the one
workload that starts and stops actors.

- `runtime/apps/beamtalk_runtime/src/beamtalk_trace_store.erl:706-716` at `d0b594874`: the four comment
  lines, the `case stats_enabled() orelse is_enabled() of ... end`, and the split into `record_lifecycle/4`
  and `record_lifecycle_on/4`. About 10 lines; `record_lifecycle_on/4` folds back into `record_lifecycle/4`.
- Keep the rest of `45df8a368`: `init_stats_flag/0` and the `code_change/3` call
  (`beamtalk_trace_store.erl:983`, `:1122`) are correctness for hot upgrade, not speed.

I would not file removal issues for the others:

- BT-5994 (`69ca9b8d4`, +188 −7) could not be measured at all. Its removal would delete
  `cell_sealed_self_send_doc` and its wiring (`self_dispatch.rs`, +164) and `sealed_self_reply/2` in
  `beamtalk_actor_send.erl`, but nothing here says whether that is a good trade.
- BT-6104 (`359b6cc09`, +84 −6) is not a speed change.

## What this does and does not show

- The three groups in the issue split. Instantiation and the warm tier pay for themselves on the
  workload they were aimed at (gof-patterns), and do nothing for the others. The tracing flag pays in
  work done on actor-heavy workloads. BT-6091 is the only one that does not.
- It does not show that any of them reached the "< 5% share" targets two of the commits set, because
  eprof shares were not re-taken. The harness (`run_all.sh`) can; the wall and reductions runs here are
  the evidence that was asked for.
- Wall time in this container cannot resolve differences under about 30% with 7 runs, or about 15% with
  15. Where a verdict depends on wall time alone it is marked. Reductions are exact.
- `bunit-collections`, `exdura-tests` and `symphony-tests` were not compared: the first changes its test
  set between the commits, and the other two need external clones and are timer-bound (the profile doc says
  so).
- Only one OTP (28.5) and one machine.

## Appendix A: scripts

`buildall.sh` builds the workloads for one tree; `wall.sh` runs them interleaved; `summ.py` makes the
tables. They live outside the repository (a `scratch` directory), and are reproduced here so the numbers
above can be repeated.

### buildall.sh

```bash
#!/usr/bin/env bash
# usage: buildall.sh <tree dir> <out dir>
set -euo pipefail
T=$(realpath "$1"); OUT=$2; BT=$T/target/release/beamtalk
H=$T/runtime/perf/real_programs
for ex in bank chat-room otp-tree gof-patterns sicp; do
  "$H/build.sh" "$BT" "$T/examples/$ex" "$H/drivers/$ex/perf_driver.bt" "$OUT/ws/$ex" 2>&1 | tail -n 1
done
FILES="array_test.bt bag_test.bt collections_test.bt collection_max_min_test.bt collection_mutations_test.bt collection_protocol_test.bt dictionary_test.bt dictionary_threaded_fold_test.bt interval_test.bt queue_test.bt set_test.bt set_edge_cases_test.bt stream_collections_test.bt stream_test.bt default_sort_test.bt list_literals_test.bt list_pattern_test.bt regex_test.bt json_test.bt string_advanced_methods_test.bt"
"$H/build_bunit.sh" "$BT" "$OUT/ws/bunit-collections" $FILES 2>&1 | tail -n 3
```

### wall.sh

```bash
#!/usr/bin/env bash
# usage: wall.sh <reps> <resultdir> <tree:label>...   interleaves trees per rep, per workload
set -uo pipefail
REPS=$1; RES=$2; shift 2; mkdir -p "$RES"
declare -A IT=([bank]=20000 [chat-room]=2000 [otp-tree]=100000 [gof-patterns]=60000 [sicp]=40 [bunit-collections]=100)
for r in $(seq "$REPS"); do
 for w in ${WLS:-bank chat-room otp-tree gof-patterns sicp bunit-collections}; do
  for spec in "$@"; do
   T=${spec%%:*}; L=${spec##*:}; TT=$(realpath "$T")
   if [ "$L" = statsOn ]; then export PERF_TRACING_STATS=1; else unset PERF_TRACING_STATS; fi
   cls=PerfDriver; [ $w = bunit-collections ] && cls=@bunit
   escript "$TT/runtime/perf/real_programs/profile.escript" wall "$TT/runtime/_build/default/lib:$TT/runtime/apps" "$(realpath out-$L)/ws/$w/_build/dev/ebin" $cls ${IT[$w]} 2>/dev/null | grep '^RESULT' | sed "s/^/$r /" >> "$RES/$L.$w.wall"
  done
 done
done
```

### summ.py

```python
#!/usr/bin/env python3
# usage: summ.py <resdir> <labelA> <labelB> ...  -> table of median (min-max) wall_ms and median reductions
import re, statistics as st, sys, glob, os
d, labels = sys.argv[1], sys.argv[2:]
wl = ["bank","chat-room","otp-tree","gof-patterns","sicp","bunit-collections"]
def load(l, w):
    p = f"{d}/{l}.{w}.wall"
    if not os.path.exists(p): return None
    rows=[dict(kv.split("=",1) for kv in line.split()[2:]) for line in open(p)]
    return [float(r["wall_ms"]) for r in rows], [float(r["reductions"]) for r in rows]
print("| workload | " + " | ".join(f"{l} wall ms: median (min-max), spread" for l in labels) + " | reductions " + " / ".join(labels) + " (M, median) |")
print("|---|" + "---|"*(len(labels)+1))
for w in wl:
    cells=[]; reds=[]
    for l in labels:
        r=load(l,w)
        if not r: cells.append("n/a"); reds.append("n/a"); continue
        t,red=r; m=st.median(t)
        cells.append(f"**{m:.0f}** ({min(t):.0f}-{max(t):.0f}), {100*(max(t)-min(t))/m:.0f}%")
        reds.append(f"{st.median(red)/1e6:.2f}")
    print(f"| {w} | " + " | ".join(cells) + " | " + " / ".join(reds) + " |")
```

## Appendix B: the disable patches

Unified diffs against `runtime/apps/beamtalk_runtime/src/` on `d0b594874`, each applied to its own copy of `runtime/`, never committed. `noPlain` replaces the verdict with `slow`; `noDeclared` does the same for `declared_fast`; `noWarm` stops the promotion into `persistent_term`; `noValueMemo` drops the `put`; `noLifecycleEarly` runs the lifecycle work whatever the flags say.

```diff
### noPlain
diff
--- main/runtime/apps/beamtalk_runtime/src/beamtalk_class_instantiation.erl
+++ variants/noPlain/runtime/apps/beamtalk_runtime/src/beamtalk_class_instantiation.erl
@@ -853,14 +853,8 @@
     beamtalk_class_derived_cache:fetch({plain_constructor, ClassName}, fun() ->
         case beamtalk_class_metadata:lookup_module(ClassName) of
             {ok, Module} when is_atom(Module) ->
-                Plain =
-                    not beamtalk_class_shadow_flags:is_shadowed(ClassName) andalso
-                        not beamtalk_class_metadata:inherits_user_class_new(ClassName),
-                {cache,
-                    case Plain of
-                        true -> {plain, Module};
-                        false -> slow
-                    end};
+                _ = Module,
+                {cache, slow};
             _ ->
                 {nocache, slow}
         end
### noDeclared
diff
--- main/runtime/apps/beamtalk_runtime/src/beamtalk_class_instantiation.erl
+++ variants/noDeclared/runtime/apps/beamtalk_runtime/src/beamtalk_class_instantiation.erl
@@ -805,7 +805,7 @@
                 case declared_fields_fetch(ClassName) of
                     {ok, Declared} ->
                         case lists:all(fun(Key) -> lists:member(Key, Declared) end, Keys) of
-                            true -> {cache, {fast, Module}};
+                            true -> _ = Module, {cache, slow};
                             false -> {cache, slow}
                         end;
                     not_found ->
### noWarm
diff
--- main/runtime/apps/beamtalk_runtime/src/beamtalk_class_derived_cache.erl
+++ variants/noWarm/runtime/apps/beamtalk_runtime/src/beamtalk_class_derived_cache.erl
@@ -355,21 +355,10 @@
 -spec promote(warm | cold, term(), integer(), atomics:atomics_ref(), term()) -> ok.
 promote(cold, _Key, _Gen, _Ref, _Value) ->
     ok;
-promote(warm, Key, Gen, Ref, Value) ->
-    case persistent_term:get(?PT_KEY(Key), undefined) of
-        {Gen, _} ->
-            ok;
-        undefined ->
-            %% A new key. With the budget spent it will never be admitted, so do
-            %% not spawn and copy `Value` for it on every hit: the tier degrades
-            %% to ETS-only, as the moduledoc says.
-            case atomics:get(Ref, ?PROMOTED_SLOT) >= ?MAX_PROMOTED of
-                true -> ok;
-                false -> promote_off_caller(Key, Gen, Ref, Value)
-            end;
-        _Stale ->
-            promote_off_caller(Key, Gen, Ref, Value)
-    end.
+promote(warm, _Key, _Gen, _Ref, _Value) ->
+    ok.
+
+-compile({nowarn_unused_function, [promote_off_caller/4, promote_current/4, store_warm/4]}).
 
 %% Make the promotion in another process, never in the caller (BT-6104).
 %%
### noValueMemo
diff
--- main/runtime/apps/beamtalk_runtime/src/beamtalk_primitive.erl
+++ variants/noValueMemo/runtime/apps/beamtalk_runtime/src/beamtalk_primitive.erl
@@ -957,7 +957,6 @@
         {Gen, {value, Module}} when Gen =/= undefined ->
             case erlang:function_exported(Module, dispatch, 3) of
                 true ->
-                    put(?VALUE_DISPATCH_MEMO_KEY(Class), {Gen, Module}),
                     Module:dispatch(Selector, Args, X);
                 false ->
                     send_map(X, Selector, Args)
### noLifecycleEarly
diff
--- main/runtime/apps/beamtalk_runtime/src/beamtalk_trace_store.erl
+++ variants/noLifecycleEarly/runtime/apps/beamtalk_runtime/src/beamtalk_trace_store.erl
@@ -711,7 +711,7 @@
     %% (`disableStats` while tracing), so both flags are checked.
     case stats_enabled() orelse is_enabled() of
         true -> record_lifecycle_on(Action, Pid, Class, Reason);
-        false -> ok
+        false -> record_lifecycle_on(Action, Pid, Class, Reason)
     end.
 
 record_lifecycle_on(Action, Pid, Class, Reason) ->
```
