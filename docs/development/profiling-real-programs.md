# Profiling real Beamtalk programs (BT-3695)

Where time goes in real Beamtalk code, ranked by measured cost. The input was the examples,
a slice of the stdlib BUnit suite and two real packages, not microbenchmarks. Nothing here
is optimised: each hotspot at or above 5% has a follow-up issue (see
[Proposed follow-ups](#proposed-follow-ups)).

## Verdict

- **The remaining ~1.8x class-side self-send cost (BT-3690) does not matter in any workload
  measured.** The compiled guard `class_self_direct_ok/4` ran **0 times** in the five examples,
  500 times in 100 rounds of the BUnit collection slice, 147 times in one run of the exdura
  tests (26.7 s) and 45 times in the symphony tests. Even at the worst microbenchmark cost
  (354 ns, not the 215 ns after BT-3690) that is at most 0.02% of wall time anywhere. See
  [BT-3690 verdict](#bt-3690-verdict).
- **Actor-heavy programs spend 40–53% of their own time in actor and `gen_server` machinery**
  (bank 40.8%, chat-room 52.9%, otp-tree 52.2%, sicp 28.1%). Generated program code is only
  about 10% there (bank 10.2%, chat-room 8.5%, otp-tree 10.4%). The cost is per-message
  bookkeeping: process-dictionary traffic (5–7%), trace store and telemetry (4–7%), and the
  `gen:call`/`gen:reply` transport (17–35%, low confidence).
  `make_self` is no longer a factor: 0.1% in bank, about 0 elsewhere.
- **Value-object code is dominated by dispatch and instantiation plumbing, not by user
  code**: in gof-patterns `beamtalk_primitive` is 20.4%, `beamtalk_class_instantiation` 12.7%
  and `beamtalk_class_derived_cache` 5.7% of own time; generated program code is 18.5%.
- **The toolchain pays a fixed ~450 ms per invocation** to boot `erl` twice, which is 93% of
  `beamtalk check` on a small package; after that, `erlc` is most of a build.
- **BT-5949 (cell mode by default, ADR 0156 phase 2 part 1) was not in the main measurement
  and landed while I was working, so the four actor workloads were re-run on it.** Wall time
  moved by −1% to −12% (only otp-tree is clear of the run-to-run spread), the share of time
  in actor machinery did not change (28–53% before and after), and the process-dictionary
  traffic per message did not go down. See [BT-5949 and cell mode](#bt-5949-and-cell-mode).

## Environment

| | |
|---|---|
| Commit (main run) | `28049009b98e926fca3a0a7f627d918b0037c1c4` (origin/main, BT-5933 merge) |
| BT-5949 in it? | **No.** PR #6228 (phase 2, part 1: cell mode by default, flag removed) merged at 11:49Z, after the main run's measurements and while its flag-preview run was finishing. BT-5948's `BEAMTALK_ACTOR_CELL_MODE` flag was in the measured commit |
| Commit (re-run) | `f4b32bf` (origin/main with BT-5949, `df2efa4`): release compiler, runtime and stdlib rebuilt. The four actor workloads only, 5 runs, same method |
| Machine | 4 vCPU Linux VM (6.18, Firecracker), x86_64 |
| Load | 1-minute load average 0.52 at the start of the main run (0.57–1.06 across the session); nothing else running while a measurement ran. The re-run started at 1.8 right after a release build and was 1.5 at its end, so it is a little less quiet than the main run |
| Erlang/OTP | 28 (erts 16.4), no JIT tuning |
| Compiler | `cargo build --release`, `beamtalk 0.8.0-dev+2804900`. Debug vs release changes only the Rust compiler, so the generated code is the same. It was measured once per build of the runtime |
| Repeats | 5 unprofiled runs per workload; median, min, max reported. Run-to-run spread on this VM is 8–23% (see table), so differences under about 15% are noise |
| External packages | `jamesc/beamtalk-exdura` `a7fade2` and `jamesc/beamtalk-symphony` `4274c66`, shallow read-only clones in a scratch directory. Nothing was pushed, and no PR was opened, in either |

## Method

Each workload is a `PerfDriver` class with a class-side `run: n` that loops the example's own
operations (drivers: `runtime/perf/real_programs/drivers/<example>/perf_driver.bt`). The package and its driver
are built into a scratch copy, so the example directories are never written to. One escript
(`profile.escript`) starts the runtime and stdlib, loads the beams, warms the workload once
(10% of the iterations, or one round) and then runs it in one of four modes:

| mode | what it gives | cost |
|---|---|---|
| `wall` | wall time, reductions, GC count and words reclaimed, nothing attached | none: these are the headline numbers |
| `cprof` | call counts per `{M,F,A}` for every process | small |
| `eprof` | own time per `{M,F,A}` summed over every process (those running at start plus any they spawn) | about 2.5x on otp-tree (25.9 µs per iteration profiled against 10.4 µs unprofiled): use it for the ranking, not for absolute cost |
| `callers` | exact caller tallies for named functions (call tracing with the `{caller}` match-spec message) | moderate |

`fprof` is also wired in for callers and callees, but its details output was too noisy to rely
on; the numbers below come from `callers`. eprof and cprof runs use a quarter of the iterations
of the wall runs for the `PerfDriver` workloads (BUnit slice and package tests: the same).
Percentages are shares of the eprof total for that workload, grouped by the table in
`summarize.py` (the one place that says what each category contains).

### Reproduce

```bash
cargo build --release -p beamtalk-cli
(cd runtime && rebar3 compile)
target/release/beamtalk build-stdlib --quiet
git clone --depth 1 https://github.com/jamesc/beamtalk-exdura  /tmp/ext/beamtalk-exdura    # read-only use
git clone --depth 1 https://github.com/jamesc/beamtalk-symphony /tmp/ext/beamtalk-symphony # read-only use

# every workload: 5 wall runs + one cprof + one eprof each, into /tmp/prof
runtime/perf/real_programs/run_all.sh target/release/beamtalk /tmp/prof 5 /tmp/ext
cat /tmp/prof/summary.tsv /tmp/prof/env.txt
python3 -I runtime/perf/real_programs/summarize.py eprof /tmp/prof/bank.eprof 15
python3 -I runtime/perf/real_programs/summarize.py cprof /tmp/prof/bank.cprof 15

# only the actor workloads (rebuild the compiler, runtime and stdlib first when the commit changes)
ONLY="bank chat-room otp-tree sicp" runtime/perf/real_programs/run_all.sh target/release/beamtalk /tmp/prof-actors 5

# the flag preview on 2804900 (the flag no longer exists on main): put
# BEAMTALK_ACTOR_CELL_MODE=1 in front of the same command

# who calls a function ranked high (exact tallies)
PROFILE_CALLERS_OF="ets:next,erlang:erase" escript runtime/perf/real_programs/profile.escript \
  callers "runtime/_build/default/lib:runtime/apps" <ebin dir> PerfDriver 1000 /tmp/callers.txt

# toolchain wall times for one scratch package (check / build / no-op / 1-file / erlc only)
python3 -I runtime/perf/real_programs/toolchain.py target/release/beamtalk /tmp/prof/ws/bank 5
```

## Workloads

| workload | what it exercises |
|---|---|
| bank | `examples/bank`: per iteration spawns 3 actors, makes about 13 `gen:call`s (spawn and stop included) and stops them |
| chat-room | `examples/chat-room`: one room broadcasting to 5 member actors (`Set` of actor refs, list `++`) |
| otp-tree | `examples/otp-tree`: two actors (`EventLogger`, `TaskWorker`), 2 synchronous calls per iteration. The supervisor tree itself is not looped (process management, not hot code) |
| gof-patterns | `examples/gof-patterns`: decorator, command + undo, composite, strategy, builder, template method (all value objects) and the observer actor |
| sicp | `examples/sicp`: a Scheme reader and evaluator running `(fact 10)` and `(fib 12)`: value objects, strings, an environment actor |
| bunit-collections | 20 collection, string, regex and JSON test files from `stdlib/test` (338 tests), run at `-j1` through `beamtalk_test_runner:run_classes/2`, 100 rounds |
| exdura-tests | `beamtalk-exdura` test suite built with the package: 194 of its 216 tests passed in this harness |
| symphony-tests | `beamtalk-symphony` test suite built with the package: 89 of its 174 tests passed in this harness |

The last two run the packages' own tests in one VM (the CLI's `beamtalk test` runs them in a
separate node and discards the compiled test beams, so they cannot be profiled that way). The
tests that did not pass here are ones that need the CLI's per-class setup; they were not
investigated. The exdura suite is not CPU bound (about 4 s of CPU across a 55 s warm-up plus
measured round, the rest is waiting on timers), so its profile says little about generated code.

### Wall time

| workload | iterations | wall ms, 5 runs (median) | min–max | spread | reductions | GCs |
|---|---|---|---|---|---|---|
| bank | 20000 | 1414,1363,1259,1454,1363 (**1363**) | 1259–1454 | 14% | 42.0M | 194804 |
| chat-room | 2000 | 466,401,417,469,402 (**417**) | 401–469 | 16% | 7.0M | 4825 |
| otp-tree | 100000 | 1037,1030,1018,1147,1069 (**1037**) | 1018–1147 | 12% | 25.9M | 37626 |
| gof-patterns | 60000 | 918,856,929,891,895 (**895**) | 856–929 | 8% | 94.1M | 66634 |
| sicp | 40 | 1487,1366,1398,1251,1396 (**1396**) | 1251–1487 | 17% | 53.8M | 108006 |
| bunit-collections | 100 | 1376,1457,1295,1156,1313 (**1313**) | 1156–1457 | 23% | 44.2M | 20951 |
| exdura-tests | 1 | 26774,26683,26808,26738,26698 (**26738**) | 26683–26808 | 0% | 17.5M | 11379 |
| symphony-tests | 1 | 89,85,81,88,85 (**85**) | 81–89 | 9% | 2.1M | 939 |

Reductions and GC counts are for the unprofiled run. Spread is (max − min) / median.

## Where the time goes

Share of eprof own time by category (this is a ranking of where work happens, not a prediction
of what a fix would save: eprof inflates short functions, and it counts a process's wall-clock
time including time spent descheduled).

| category | bank | chat-room | otp-tree | gof-patterns | sicp | bunit-collections | exdura-tests | symphony-tests |
|---|---|---|---|---|---|---|---|---|
| actor / gen_server machinery | 40.8% | 52.9% | 52.2% | 0.4% | 28.1% | 13.4% | 10.3% | 15.4% |
| message dispatch + primitives | 1.0% | 3.2% | 2.1% | 23.2% | 10.1% | 0.1% | 0.0% | 0.0% |
| class dispatch (other) | 3.1% | 0.4% | 0.0% | 22.0% | 4.0% | 1.8% | 0.3% | 0.1% |
| class-side self-send scope | 0.0% | 0.0% | 0.0% | 0.2% | 0.0% | 0.0% | 0.0% | 0.0% |
| generated program code | 10.2% | 8.5% | 10.4% | 18.5% | 14.8% | 0.0% | 0.3% | 0.0% |
| generated stdlib code | 0.1% | 0.3% | 0.7% | 4.1% | 3.1% | 0.1% | 0.1% | 0.0% |
| errors / exceptions | 0.0% | 0.0% | 0.0% | 0.0% | 0.0% | 0.4% | 0.0% | 0.0% |
| VM / OTP libraries | 36.7% | 32.1% | 30.9% | 28.1% | 34.1% | 8.6% | 13.3% | 7.9% |
| other runtime | 8.0% | 2.6% | 3.7% | 3.7% | 5.7% | 75.6% | 75.7% | 76.6% |

How to read it:

- **actor / gen_server machinery** is `beamtalk_actor*`, `gen_server`, `gen`, `proc_lib`, the
  trace store and the author-propagation helper. It is the actor-dispatch share asked for in
  the issue.
- **VM / OTP libraries** is `erlang`, `ets`, `maps`, `lists`, `atomics`, `persistent_term` and
  similar. In the actor workloads this is mostly the same machinery seen from below
  (`erase`, `put`, `ets:lookup`, `atomics`).
- **class-side self-send scope** is `class_self_direct_ok`, `class_self_send`,
  `class_self_dispatch_local`, `shadow_free`, `direct_call_ok` and `beamtalk_class_shadow_flags`.
  gof-patterns shows 0.2%: that is `body_route/2` on the ordinary class-side send path
  (`class_send`, 30,000 calls), not on a self-send.
- **other runtime** for the three test-suite rows is the BUnit runner, the code server and
  file-system calls (see follow-up on the runner); generated code is under 1% there.

### Top functions by self time

Functions at or above 5% are the ones with a follow-up. The tables list the top six.

**bank** (eprof, 1082 ms attributed)

| # | function | self | calls |
|---|---|---|---|
| 1 | `gen:do_call/4` | 5.8% | 65,000 |
| 2 | `ets:lookup/2` | 4.6% | 170,000 |
| 3 | `bt@bank@account:handle_call/3` | 4.4% | 40,000 |
| 4 | `erlang:erase/1` | 3.7% | 400,001 |
| 5 | `ets:next/2` | 3.2% | 90,000 |
| 6 | `erlang:put/2` | 2.9% | 270,001 |

**chat-room** (eprof, 61 ms attributed)

| # | function | self | calls |
|---|---|---|---|
| 1 | `gen:reply/2` | 23.3% | 3,013 |
| 2 | `erlang:demonitor/2` | 8.9% | 3,018 |
| 3 | `erlang:'++'/2` | 5.6% | 3,006 |
| 4 | `gen:do_call/4` | 4.1% | 3,012 |
| 5 | `bt@chat_room@chat_member:handle_call/3` | 3.2% | 2,501 |
| 6 | `erlang:erase/1` | 2.9% | 24,049 |

**otp-tree** (eprof, 649 ms attributed)

| # | function | self | calls |
|---|---|---|---|
| 1 | `gen:reply/2` | 9.8% | 50,053 |
| 2 | `gen:do_call/4` | 5.4% | 50,052 |
| 3 | `erlang:erase/1` | 4.3% | 400,401 |
| 4 | `erlang:'++'/2` | 3.7% | 25,002 |
| 5 | `gen_server:loop/5` | 3.2% | 50,058 |
| 6 | `bt@otp_tree@event_logger:handle_call/3` | 3.1% | 25,050 |

**gof-patterns** (eprof, 1871 ms attributed)

| # | function | self | calls |
|---|---|---|---|
| 1 | `beamtalk_primitive:send/3` | 5.6% | 840,301 |
| 2 | `erlang:function_exported/3` | 4.5% | 1,006,208 |
| 3 | `persistent_term:get/2` | 3.5% | 735,621 |
| 4 | `beamtalk_primitive:dispatch_via_module/3` | 3.2% | 450,301 |
| 5 | `beamtalk_class_derived_cache:generation/0` | 3.2% | 345,000 |
| 6 | `beamtalk_class_instantiation:check_init_args/5` | 2.9% | 165,002 |

**sicp** (eprof, 1539 ms attributed)

| # | function | self | calls |
|---|---|---|---|
| 1 | `ets:lookup/2` | 5.1% | 250,251 |
| 2 | `bt@sicp@scheme@scheme_eval:'eval:in:'/3` | 4.0% | 59,584 |
| 3 | `beamtalk_class_derived_cache:fetch/3` | 3.3% | 181,126 |
| 4 | `bt@sicp@scheme@scheme_env:handle_call/3` | 3.2% | 50,032 |
| 5 | `gen:do_call/4` | 2.8% | 50,032 |
| 6 | `persistent_term:get/2` | 2.7% | 409,961 |

**bunit-collections** (eprof, 428 ms attributed)

| # | function | self | calls |
|---|---|---|---|
| 1 | `erl_prim_loader:archive_split/3` | 24.0% | 1,668,800 |
| 2 | `prim_file:read_file_nif/1` | 11.1% | 17,900 |
| 3 | `prim_file:get_cwd_nif/0` | 6.6% | 9,900 |
| 4 | `prim_file:read_info_nif/2` | 5.6% | 9,200 |
| 5 | `prim_file:internal_name2native/1` | 4.0% | 27,100 |
| 6 | `erlang:universaltime_to_localtime/1` | 3.8% | 6,900 |

**exdura-tests** (eprof, 301 ms attributed)

| # | function | self | calls |
|---|---|---|---|
| 1 | `prim_file:del_dir_nif/1` | 26.0% | 477 |
| 2 | `prim_tty:is_usascii/1` | 12.7% | 646,974 |
| 3 | `prim_file:read_info_nif/2` | 6.8% | 5,412 |
| 4 | `erlang:universaltime_to_localtime/1` | 5.8% | 8,080 |
| 5 | `prim_file:make_dir_nif/1` | 2.5% | 477 |
| 6 | `gen_server:loop/5` | 2.4% | 10,144 |

**symphony-tests** (eprof, 29 ms attributed)

| # | function | self | calls |
|---|---|---|---|
| 1 | `prim_file:del_dir_nif/1` | 20.8% | 42 |
| 2 | `prim_tty:is_usascii/1` | 10.6% | 34,130 |
| 3 | `prim_file:read_info_nif/2` | 9.4% | 777 |
| 4 | `erlang:universaltime_to_localtime/1` | 5.9% | 780 |
| 5 | `prim_file:get_cwd_nif/0` | 5.7% | 543 |
| 6 | `prim_file:make_dir_nif/1` | 4.8% | 42 |

### Top functions by call count

**bank** (cprof, 7.02M calls)

| # | function | calls | share |
|---|---|---|---|
| 1 | `erlang:erase/1` | 400,001 | 5.7% |
| 2 | `erlang:put/2` | 270,001 | 3.8% |
| 3 | `atomics:get/2` | 250,007 | 3.6% |
| 4 | `atomics:add/3` | 210,000 | 3.0% |
| 5 | `persistent_term:get/2` | 185,003 | 2.6% |

**chat-room** (cprof, 0.26M calls)

| # | function | calls | share |
|---|---|---|---|
| 1 | `erlang:erase/1` | 24,049 | 9.1% |
| 2 | `beamtalk_primitive:string_to_binary/1` | 12,000 | 4.6% |
| 3 | `erlang:put/2` | 10,054 | 3.8% |
| 4 | `atomics:add/3` | 9,042 | 3.4% |
| 5 | `atomics:get/2` | 7,107 | 2.7% |

**otp-tree** (cprof, 4.00M calls)

| # | function | calls | share |
|---|---|---|---|
| 1 | `erlang:erase/1` | 400,401 | 10.0% |
| 2 | `erlang:put/2` | 225,159 | 5.6% |
| 3 | `atomics:add/3` | 150,158 | 3.8% |
| 4 | `atomics:get/2` | 100,130 | 2.5% |
| 5 | `erlang:function_exported/3` | 100,106 | 2.5% |

**gof-patterns** (cprof, 16.65M calls)

| # | function | calls | share |
|---|---|---|---|
| 1 | `erlang:function_exported/3` | 1,006,208 | 6.0% |
| 2 | `beamtalk_message_dispatch:send/3` | 840,905 | 5.0% |
| 3 | `beamtalk_primitive:send/3` | 840,301 | 5.0% |
| 4 | `persistent_term:get/2` | 735,622 | 4.4% |
| 5 | `atomics:get/2` | 541,229 | 3.2% |

**sicp** (cprof, 9.80M calls)

| # | function | calls | share |
|---|---|---|---|
| 1 | `persistent_term:get/2` | 409,962 | 4.2% |
| 2 | `erlang:erase/1` | 400,257 | 4.1% |
| 3 | `erlang:put/2` | 374,025 | 3.8% |
| 4 | `atomics:get/2` | 326,509 | 3.3% |
| 5 | `erlang:whereis/1` | 276,461 | 2.8% |

**bunit-collections** (cprof, 27.77M calls)

| # | function | calls | share |
|---|---|---|---|
| 1 | `erl_prim_loader:archive_split/3` | 1,668,800 | 6.0% |
| 2 | `filename:join1/4` | 1,501,000 | 5.4% |
| 3 | `filename:do_flatten/2` | 1,468,400 | 5.3% |
| 4 | `beamtalk_module_name:is_class_module/1` | 1,305,600 | 4.7% |
| 5 | `filename:dirname/4` | 1,096,400 | 3.9% |

**exdura-tests** (cprof, 9.77M calls)

| # | function | calls | share |
|---|---|---|---|
| 1 | `io_lib_format:cdata_to_chars/1` | 846,563 | 8.7% |
| 2 | `prim_tty:is_usascii/1` | 646,976 | 6.6% |
| 3 | `filename:do_flatten/2` | 576,097 | 5.9% |
| 4 | `file:file_name_1/2` | 465,260 | 4.8% |
| 5 | `filename:join1/4` | 411,149 | 4.2% |

**symphony-tests** (cprof, 1.24M calls)

| # | function | calls | share |
|---|---|---|---|
| 1 | `filename:join1/4` | 85,137 | 6.9% |
| 2 | `filename:do_flatten/2` | 84,235 | 6.8% |
| 3 | `beamtalk_module_name:is_class_module/1` | 78,776 | 6.3% |
| 4 | `file:file_name_1/2` | 69,656 | 5.6% |
| 5 | `filename:dirname/4` | 60,689 | 4.9% |

Process-dictionary and `atomics` traffic leads every actor workload: per synchronous actor call
bank does 6.2 `erase` and 4.2 `put`, otp-tree 8.0 and 4.5, sicp 8.0 and 7.5.

### Actor workloads, by module (eprof own time)

| workload | trace_store | telemetry | announcements | actor_state | refactor_support | actor | actor_send | derived_cache |
|---|---|---|---|---|---|---|---|---|
| bank | 4.8% | 2.2% | 3.3% | 2.8% | 1.4% | 7.1% | 3.3% | 2.7% |
| chat-room | 2.7% | 1.7% | 0.0% | 2.9% | 1.4% | 8.1% | 3.2% | 0.3% |
| otp-tree | 4.2% | 2.7% | 0.0% | 5.6% | 2.1% | 10.3% | 4.4% | 0.0% |
| sicp | 2.5% | 1.5% | 0.2% | 5.3% | 0.9% | 4.3% | 3.0% | 3.9% |

Exact callers (call tracing, bank): the `erase`s come from `beamtalk_actor_state:forget_excused/1`,
`beamtalk_actor:clear_pending_actions/0`, `beamtalk_actor_state:uninstall/1` and
`beamtalk_actor:uninstall_call_from/0`; the `put`s from `beamtalk_actor_state:store/1`, `:install/1`,
`beamtalk_actor:restore_propagated_ctx/1` and `:install_call_from/1`; the `ets:next` calls (3.2%
of bank) from `beamtalk_announcements:subscribed_classes_from/2`, a scan on each actor spawn
or stop; the `atomics` and 16,000 of 34,000 `ets:lookup` calls (per 1,000 iterations) from
`beamtalk_trace_store:add_sample/4` and `record_dispatch/6`.

### Unexpected

- `examples/chat-room` is quadratic by construction: `history ++ #(x)` and `inbox ++ #(msg)` copy
  the list on every message, so 4,000 messages take 16x the time of 1,000 (1.83 s against 0.11 s).
  This is the example's code, not the runtime; the driver uses 2,000 iterations.
- `beamtalk_stack_frame:class_segment/1` ran 652,800 times in 100 BUnit rounds, from
  `beamtalk_stack_frame:wrap/1` on every Beamtalk exception, and `file:get_cwd/0` is a
  `file_server` round trip per rendered frame. It is under 5% of anything here, so it is listed in
  the runner follow-up and not filed on its own.
- The BUnit runner reloads test modules each round (`code_server:mod_to_bin/3`, about 117 module
  reads per round). I did not find out why.

## BT-3690 verdict

Question: does the remaining ~1.8x class-side open self-send cost (115 ns baseline, 354 ns on
main, 215 ns after BT-3690) matter in a real workload?

Count of calls to the compiled class-side self-send guard (`beamtalk_class_dispatch:class_self_direct_ok/4`,
from cprof; `class_self_send/3`, the slow path, was called 0 times anywhere):

| workload | `class_self_direct_ok` calls | profiled wall time | worst-case cost at 354 ns | share |
|---|---|---|---|---|
| bank, chat-room, otp-tree, gof-patterns, sicp | 0 | 0.4–1.4 s each | 0 | 0% |
| bunit-collections (100 rounds) | 500 | 1.3 s | 177 µs | 0.013% |
| exdura tests (1 round) | 147 | 26.7 s | 52 µs | 0.0002% |
| symphony tests (1 round) | 45 | 85 ms | 16 µs | 0.019% |

This uses the microbenchmark's own per-send number as an upper bound, so it is a bound and
not a measurement of the guard in situ. To lose 1% of wall time at the 100 ns difference between
215 ns and 115 ns, a program would need one class-side self-send per 10 µs of runtime. Five of
the measured programs have none; the densest of the others (the symphony tests) has one per
1.9 ms, about 190 times too sparse, and exdura has one per 182 ms.

The BT-3675 scope machinery (tokens, commit, read, export) is not in the runtime at this commit: I
found no function by those names, and the self-send path is the persistent_term guard from
ADR 0153. Its share of own time is 0.0% in every workload except gof-patterns (0.2%, the ordinary
class-side send, not a self-send).

**Verdict: no. BT-3690 should not get further work on measured grounds.** It should be revisited
only if a program with class-side self-sends in a hot loop appears. A good place to look would be
class-method-heavy numeric or parsing code, none of which is in the examples or in the two
packages.

## BT-5949 and cell mode

BT-5949 (ADR 0156 phase 2, part 1: cell mode becomes the default for actor methods and the
`BEAMTALK_ACTOR_CELL_MODE` flag goes away) merged while this was being measured. The main
run is therefore on the old actor-state compilation. Two other measurements bracket it:

- **flag preview**: the same commit (`2804900`) rebuilt with `BEAMTALK_ACTOR_CELL_MODE=1`, run
  right after the main run;
- **after**: `f4b32bf` (BT-5949 merged), the four actor workloads re-run from a clean rebuild.

Wall time, median (min–max) of 5 runs, ms:

| workload | before (2804900) | flag preview | after (f4b32bf) | after vs before |
|---|---|---|---|---|
| bank | 1363 (1259–1454) | 1351 (1219–1497) | 1343 (1243–1441) | −1% |
| chat-room | 417 (401–469) | 408 (400–503) | 392 (381–413) | −6% |
| otp-tree | 1037 (1018–1147) | 990 (874–1083) | 913 (818–955) | −12% |
| sicp | 1396 (1251–1487) | 1291 (1253–1424) | 1301 (1222–1368) | −7% |

Only otp-tree's ranges do not overlap. The other three changes are inside the run-to-run
spread (12–17%), so they show no clear gain and no loss.

What the profiles say, before and after (eprof own-time share; cprof counts per synchronous actor call):

| workload | actor machinery | generated program code | `erase` per call | `put` per call | `beamtalk_actor_state` | `beamtalk_trace_store` |
|---|---|---|---|---|---|---|
| bank | 40.8% → 40.5% | 10.2% → 9.3% | 6.2 → 6.2 | 4.2 → 4.8 | 2.8% → 3.9% | 4.8% → 5.3% |
| chat-room | 52.9% → 52.8% | 8.5% → 9.5% | 8.0 → 8.0 | 3.3 → 5.0 | 2.9% → 3.8% | 2.7% → 2.8% |
| otp-tree | 52.2% → 51.8% | 10.4% → 11.5% | 8.0 → 8.0 | 4.5 → 5.0 | 5.6% → 5.4% | 4.2% → 4.5% |
| sicp | 28.1% → 27.9% | 14.8% → 14.0% | 8.0 → 8.0 | 7.5 → 5.5 | 5.3% → 4.7% | 2.5% → 2.6% |

So cell mode as the default does not remove the per-message process-dictionary traffic or the
bookkeeping around it, and the actor-dispatch share stays at 28–53%. The process-dictionary
and trace-store follow-ups (BT-5983, BT-5984) apply to the code after BT-5949. The rest of
phase 2 (deleting the bracket machinery) is later work and was not measured. The class-side
self-send result is unaffected: `class_self_direct_ok` is still 0 calls in the four actor
workloads after the merge. gof-patterns and the test-suite workloads were not re-run on
`f4b32bf`.

## Toolchain profile

Release compiler on the same machine, median of 5 (min–max), wall time. Each package is a
scratch copy.

| package | `check` | `build --force` | `build`, nothing changed | `build`, one file touched | `erlc +from_core`, all `.core`, one process |
|---|---|---|---|---|---|
| empty (1 class) | 493 ms (484–557) | 800 ms (741–887) | 583 ms (543–624) | n/a | n/a |
| bank (6 files) | 498 ms | 998 ms | 571 ms | 1067 ms | 725 ms |
| gof-patterns (35 files) | 581 ms | 1281 ms | 560 ms | 849 ms | 1314 ms |
| exdura with tests (89 files) | 984 ms | 8265 ms | 1081 ms | 1298 ms | 15914 ms |

- `beamtalk --version` takes 2 ms. `beamtalk check` on a one-class package takes 493 ms, because the
  CLI starts `erl` **twice** (`strace -f -e execve`) to print the OTP release and ERTS versions,
  and one such start takes 224 ms (median of 7) on its own. That is about 93% of `check` and
  about 45% of `build --force` on bank. The spec cache itself loads in 52 ms.
- After the fixed cost, the BEAM compile dominates: exdura's `.core` files take 15.9 s through one
  `erlc` process and the build gets it down to 8.3 s by running them in parallel, while `check`
  (parse and semantic analysis for all 89 files) is 0.98 s. A `build` with nothing changed costs
  the same fixed 0.5–1.1 s as `check`.
- `beamtalk test` in `examples/bank` (36 tests): 2886 ms median (2796–3027). A no-op `build` alone is 571 ms; the rest is starting the
  test node, compiling and running the tests (not separated).
- The full stdlib `beamtalk test` (542 files, 10,539 tests) ran once, cold, in 195 s wall (the
  CLI reports 194.9 s, so that includes compiling the tests). One run, no spread, and compile
  phases inside it were not separated. In-VM, the 338-test collection slice runs a round in 13 ms,
  about 39 µs per test, so almost all of the 195 s is compiling and starting up, not running tests.
- `beamtalk build-stdlib`, up to date: 4 ms. First build in this session: 8.5 s (130 modules), once.

The numbers in [`perf-after-port.md`](perf-after-port.md) are from the old backend and are
historical; they are not comparable.

### BEAM compile breakdown (BT-5993)

**Superseded by BT-7052: no build uses `no_ssa_opt` any more, and none may.** The option computes
wrong results (see the end of this section). The measurements below show where BEAM compile time goes.

Release compiler, main `7412750`, 4 vCPU, exdura with its tests (89 modules, 26.1 MB of `.core`
for 2.3 MB of `.beam`). `beamtalk build` already runs one warm `beamtalk_build_worker` BEAM node
that compiles in memory (`core_scan`, `core_parse`, `compile:forms`) on one worker per scheduler,
so "one warm in-VM compile server" was not an option left to try: the 8.3 s is that server.
Per-module numbers below are one process, one module at a time, OTP 28.5, after a 3-module warm-up.

**Where the time goes, per phase** (sum over the 89 modules, one process): `core_scan` 4.9 s,
`core_parse` 0.7 s, `compile:forms` 11.3 s; 16.8 s in all. Inside `compile:forms` for the largest
module (`workflow_engine`, 2.4 MB `.core`, `erlc +time`): `beam_ssa_opt` 1.75 s of about 3.0 s
(58%; its sub-passes `ssa_opt_dead` 20%, `ssa_opt_live` 13%, `ssa_opt_alias` 6%, `ssa_opt_cse` 6%),
`parse_core` 0.66 s (22%), everything else under 0.11 s each.

**What makes a module slow: its size, and most of the size is metadata.** Compile time follows
`.core` size (R² 0.86 against `.core` bytes, 0.82 against `.beam` bytes; scan time R² 0.99).
78% of the `.core` text (20.4 of 26.1 MB) is Core Erlang binary literals written one segment per
byte, `#<104>(8,1,'integer',['unsigned'|['big']])`, about 48 bytes of text per byte of data. They are
the class metadata that `register_class/0` carries: `methodSource` (1.4 MB in `workflow_engine`
alone), `methodDocs` (0.4 MB), `methodSignatures` (0.1 MB), `classDoc`, `classMethodSource`. The
`-| [line, file]` annotations are 2.9% of the text and are not the cause. The six slowest modules
are 44% of the total time (`workflow_engine` 2.3 s, `workflow_context` 1.7 s, `event_store` 1.3 s,
`exdura_http_server` 0.95 s, then two test files); 34 source modules take 9.2 s and the 55 test
modules 7.6 s.

To size the metadata share, the same 89 `.core` files were rewritten with every byte-segment binary
replaced by one segment (not a candidate change, only a measurement), and compiled on 4 workers
(wall ms, median of 3, scan + parse + compile):

| `.core` | default flags | `no_ssa_opt` |
|---|---|---|
| as generated (26.1 MB) | 5706 | 2815 |
| metadata binaries removed (5.9 MB) | 4366 | 1376 |

**`erlc` flags**, same harness, as generated, median of 3 (wall ms):

| flags | wall | vs default |
|---|---|---|
| default (`debug_info`, `clint`) | 5706 | |
| `no_ssa_opt` | 2815 | -51% |
| `no_copt` | 5662 | -1% |
| `no_bool_opt` | 5500 | -4% |
| `no_type_opt` | 5285 | -7% |
| `no_share_opt` | 6143 | +8% |
| `no_bsm_opt` | 6483 | +14% |
| `no_ssa_opt` + `no_copt` + `no_bool_opt` + `no_type_opt` + `no_bsm_opt` + `no_share_opt` | 2815 | -51% |
| `no_ssa_opt` + `no_postopt` | 2936 | -49% |

Only `no_ssa_opt` matters; the other flags are inside the run-to-run spread or make it slower
(`no_bsm_opt`, `no_share_opt` leave work for later passes), and adding them to `no_ssa_opt`
saves nothing.

**Benchmarks and profiling need `--optimize` (BT-6099).** A default build adds development checks
(ADR 0167 §4). While it also used `no_ssa_opt`, `benchmarks/vs-elixir` row 11f (`[a > i] whileTrue:`
in `timesRepeat:`) measured 191 ns, 20 reductions, 27 words against 60 ns, 19 reductions, 7 words
with the same `.core` and full `erlc` passes. `benchmarks/vs-elixir/run.sh`, `benchee.sh`,
`benchmarks/dispatch-overhead/run.sh` and the `runtime/perf/real_programs` and
`runtime/perf/actor_real_bench` build scripts pass `--optimize`, and the first three print it in
their header. Default builds made between BT-5993 and BT-7052 are not comparable with either.

**What BT-5993 did, until BT-7052:** the default build passed `no_ssa_opt`; `beamtalk release` and
`beamtalk build --escript` did not. Measured with the CLI, same machine,
each binary run back to back after a warm-up build, median of 5 (min–max):

| package | `build --force` before | `build --force` after | 1-file `build` before | 1-file `build` after |
|---|---|---|---|---|
| bank (6 files) | 953 ms (921–1016) | 782 ms (760–856) | 839 ms | 765 ms |
| gof-patterns (35) | 1249 ms (1136–1370) | 1060 ms (984–1083) | 678 ms | 625 ms |
| exdura with tests (89) | 8579 ms (8458–9629) | 6175 ms (6036–6415) | 1163 ms | 1251 ms |

exdura `build --force` is 28% faster. The one-file rebuild is already dominated by the fixed
startup cost and does not move (exdura reads 8% slower, inside the spread of the two runs). One
caveat on method: the two binaries have different build identities, so the first build after
switching rebuilds every dependency (about 25 s on exdura) and was discarded; alternating the
binaries run by run measures that rebuild, not the compile.

**Reverted in BT-7052: `no_ssa_opt` is not safe.** It keeps phi nodes that nothing reads, and OTP
28 and 29 can then give such a phi the register of a live one in the same block, so valid Core
Erlang computes a wrong result (optional map keys and `#(a | r) := l` with a variable that nothing
reads). Switching the passes off one by one and keeping dead-code removal crashed OTP 29 on ordinary
loops. OTP tests its passes together, so every build now runs all of them (`compile_core_forms/1` in
`beamtalk_build_worker.erl`). The suites had passed with `no_ssa_opt` because `beamtalk test` always
compiled test files with every pass.

What that costs, release CLI, 4 schedulers, OTP 28.5, two toolchains that differ only in this
option, alternating, median (min–max) of 7 for bank and gof-patterns and of 3 for exdura:

| package | `--force`, `no_ssa_opt` | `--force`, every pass | 1 file, `no_ssa_opt` | 1 file, every pass |
|---|---|---|---|---|
| bank | 538 ms (518–559) | 619 ms (607–725) | 505 ms (473–552) | 604 ms (574–626) |
| gof-patterns | 643 ms (624–676) | 776 ms (758–793) | 468 ms (452–487) | 496 ms (483–515) |
| exdura (60 files) | 4204 ms (4170–4214) | 10293 ms (10082–10428) | 3314 ms (3308–3348) | 8564 ms (8279–8833) |

The one-file rows change the package's largest file. For exdura that is `execution_process` (1.9 MB of
`.core`), which takes 6.7 s of `compile:forms` alone against 1.4 s and so sets the time of the whole
build; the cost is spread over the passes (`ssa_opt_type_continue` 23%, `ssa_opt_dead` 20%,
`ssa_opt_sink` 17%, `ssa_opt_live` 14%). A one-file change of `activity_pool` (213 KB) goes from
1052 to 1439 ms. A class reloaded in the REPL was always compiled with every pass. A loop of 20
million iterations runs in 151 ms instead of 243 ms.

**What is left, and what this did not try.** With `no_ssa_opt` the remaining BEAM time was mostly
the metadata text itself: scanning and parsing 20 MB of per-byte segments costs about 1.4 s of
the 2.8 s (table above). Emitting the metadata as `call 'erlang':'list_to_binary'("...")` instead
compiles to the same literal (checked on a small module: `erlc` folds it to a `{literal, <<...>>}`)
and is about 4 bytes of text per byte of data instead of 48, and would also shorten release builds.
It was left for its own change.

**Done in BT-6764.** Method sources, doc comments, signatures and protocol sources are now written that
way (`leaf::embedded_text`), and the `.core` text is scanned a line at a time (`beamtalk_core_text`).
Generated classes of about half comments, half code; "heap" is the smallest `max_heap_size` that
scan and parse fit in, which is what a live reload's install job is limited on (512 MB by default):

| class source | `.core` before | after | heap before | after | live reload before | after |
|---|---|---|---|---|---|---|
| 10 KB | 0.8 MB | 0.2 MB | 80 MB | 12 MB | 0.7 s | 0.6 s |
| 50 KB | 3.5 MB | 0.8 MB | 576 MB | 52 MB | 3.1 s | 2.2 s |
| 200 KB | 14.1 MB | 3.1 MB | 2–2.5 GB | 208 MB | refused | 9.2 s |

`beamtalk build --force` of the three went from 8.1 s to 5.0 s (median of 3). Every `.beam` file, the
stdlib's 135 included, is byte-identical. String literals in user code were still one segment per byte
(until BT-7327).

**Done in BT-7327.** A test for a `String` is one tuple pattern instead of three nested tests, each with
its own copy of the dynamic send, and a string in an expression is written as one string at every
size. Modules compiled one after another in one process, median of 3 (factory) or 5 runs:

| package | `.core` before | after | scan and parse before | after | compile before | after |
|---|---|---|---|---|---|---|
| beamtalk-factory, 329 classes | 57.0 MB | 50.0 MB | 7.7 s | 6.3 s | 55.7 s | 51.0 s |
| exdura, 65 classes | 7.9 MB | 7.6 MB | 1.06 s | 0.99 s | 8.13 s | 7.76 s |
| stdlib, 139 modules | 9.3 MB | 9.1 MB | 0.86 s | 0.81 s | 3.89 s | 3.82 s |

The string literals alone leave every `.beam` file's code byte-identical.

## What was not measured

- `perf` and flame graphs: there is no `perf` binary in this environment and no installable one
  behind the proxy, so no native-level or JIT-level view. Everything is Erlang-level (eprof,
  cprof, call tracing).
- GC and message passing beyond counts: the table has GC counts and reclaimed words per run and
  cprof counts for `gen:do_call`, `erlang:send`, but no per-process heap, mailbox-length or
  scheduler-utilisation data.
- Debug-profile compiler, macOS, Windows, a release build of the runtime, distribution, the REPL,
  LSP, MCP and the CLI test-node startup cost in detail.
- Compiler phases inside `build` (parse, semantic analysis, codegen separately): only `check`
  (parse plus semantic analysis) against everything, and `erlc` alone. A phase breakdown would
  need timing in the compiler itself.
- The 22 exdura and 85 symphony tests that did not pass in the in-process harness, and any test
  that depends on the network.
- Whether any hotspot is worth fixing: eprof shares are a ranking, not a prediction. Every
  follow-up carries its own acceptance measure.
- Microbenchmark numbers from BT-3690 (115, 215, 354 ns) were quoted, not re-measured, and are
  used only as the upper bound in the verdict.

## Proposed follow-ups

Filed in Linear as children of BT-3695 (team BT, labels: area, size, `Improvement`,
`performance`). Threshold: at least 5% of own time in some workload.

| issue | title | size | evidence (eprof share) | suggested fix |
|---|---|---|---|---|
| BT-5983 | Actor dispatch: ~6–8 process-dictionary `erase` and ~4 `put` per message | S | erase+put 6.5% bank, 7.0% otp-tree, 5.0% sicp, 4.2% chat-room; unchanged in cell mode | one map under one key per call, or skip the erase when the install did not run |
| BT-5984 | Actor dispatch: always-on trace store and telemetry cost | M | trace_store + telemetry 7.0% bank, 6.9% otp-tree | one flag read when tracing is off; sample when on |
| BT-5992 | Actor sync call transport: `gen:call`/`gen:reply`/`demonitor` | M | `gen` + `gen_server` 16.9% bank, 25.5% otp-tree, 34.7% chat-room (low confidence: eprof counts descheduled time) | unprofiled A/B against a raw `gen_server:call` first |
| BT-5986 | Instantiation (`Foo new`, `Foo withX:`) runs about 8 runtime checks per object | M | `beamtalk_class_instantiation` 12.7% gof-patterns | per-class "plain constructor" flag read once, as the class-side guard does |
| BT-5987 | `beamtalk_class_derived_cache:fetch/generation` ETS + atomics read per call | S | 5.7% gof-patterns, 3.9% sicp, 2.7% bank; `ets:lookup` 5.1% of sicp | persistent_term keyed by generation |
| BT-5988 | `beamtalk_primitive:send/3` probes `function_exported/3` on every send | M | `beamtalk_primitive` 20.4% gof-patterns, 9.1% sicp; 1.0M `function_exported` calls | resolve the dispatch module per class, not per send |
| BT-5989 | BUnit runner and exception frames: file-system and code-server traffic | S | `prim_file` 33–58% and `erl_prim_loader` 31% of in-process test time | cache cwd per exception render, memoise `is_class_module/1`, find the per-round module reload |
| BT-5990 | `beamtalk check`/`build`/`test` boot `erl` twice (~450 ms) | S | 93% of `check` on a small package | read the OTP version from `releases/<N>/OTP_VERSION` and the `erts-` directory |
| BT-5993 | erlc is most of a package `build --force` | M | exdura: 15.9 s single-process erlc against 8.3 s parallel build and 1.0 s `check` | reverted in BT-7052: `no_ssa_opt` computes wrong results (see BEAM compile breakdown) |

Below the threshold but worth knowing: `beamtalk_announcements:subscribed_classes_from/2` is a
3.3% ETS scan in bank on every actor spawn or stop; `beamtalk_class_dispatch:class_send` costs
about 1.6% in total in gof-patterns; `beamtalk_stack_frame` per-exception work (see Unexpected).

No follow-up is proposed for the class-side self-send guard (BT-3690): see the verdict.

## Files

| file | purpose |
|---|---|
| `runtime/perf/real_programs/profile.escript` | run one workload in `wall`, `cprof`, `eprof`, `fprof` or `callers` mode |
| `runtime/perf/real_programs/run_all.sh` | build every workload and measure it (5 wall runs, 1 cprof, 1 eprof each) |
| `runtime/perf/real_programs/build.sh` | build an example plus its driver into a scratch package |
| `runtime/perf/real_programs/build_bunit.sh` | build a slice of `stdlib/test` into a scratch package |
| `runtime/perf/real_programs/build_package_tests.sh` | build a package and its tests into a scratch package |
| `runtime/perf/real_programs/summarize.py` | eprof and cprof dumps to ranked tables and category shares |
| `runtime/perf/real_programs/toolchain.py` | toolchain wall times for one package |
| `runtime/perf/real_programs/drivers/<example>/perf_driver.bt` | the five example drivers |
