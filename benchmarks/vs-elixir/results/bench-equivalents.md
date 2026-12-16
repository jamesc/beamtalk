# Equivalent comparisons for rows 13 and 16

Before this change, the Elixir side that rows 16a, 16b and 16d took their
ratio against was a bare `spawn_monitor(fn -> :ok end)`. That is a floor (a
process with no GenServer behind it), not the same program, so the 16a ratio
(11x in a full run) overstated the gap. The rows now compare against
`VeBench.Runner`, a GenServer started the way `spawnMonitoredAsync` starts an
actor (proc_lib spawn with a monitor, `init/1`, `gen_server:enter_loop`),
whose `init` asks for `{:continue, :run}` and whose `handle_continue` stops
it. The bare `spawn_monitor` stays as an alternate, marked `floor`.

Rows 13a, 13b, 13c and 13e took their ratio against `apply/3`. The Beamtalk
side compiles to a direct call, so the equivalent is the direct call; `apply`
stays as an alternate. Here the two cost the same.

## Conditions

| | |
|---|---|
| Commit | `main` at `ff4e28688` plus this change |
| Compiler | installed `dist/` build, `beamtalk build --optimize` |
| Machine | Apple M5 Max, 18 schedulers, OTP 28 (erts 16.4), Elixir 1.20.1, shared with other work |
| Rounds | 5 |

## Summary (ns per op, net)

| Row | BT | EX equivalent | ratio | EX floor | ratio vs floor | BT, trace off | EX equivalent, trace off | ratio, trace off |
|---|--:|--:|--:|--:|--:|--:|--:|--:|
| 16a | 8239 | 1009 | 8.2 | 718 | 11.5 | 2963 | 792 | 3.7 |
| 16b | 8253 | 1019 | 8.1 | 711 | 11.6 | 2938 | 783 | 3.8 |
| 16c | 8631 | 2128 | 4.1 | - | - | 3382 | 1647 | 2.1 |
| 16d (100 per op) | 296655 | 112100 | 2.6 | 105392 | 2.8 | 169865 | 91407 | 1.9 |

Untraced, the start-up gap against the same Elixir program is 2-4x. The
GC trace inflates the Beamtalk side of these rows more than the Elixir side,
as the Benchee section of the README found, so take the time ratio for
process-start rows from the trace-off run (`VS_BENCH_NO_TRACE=1`).

## Full run (GC trace on)

### Results (median of rounds, net of each side's loop baseline)

| Row | Operation | BT ns | BT red | BT words | EX ns | EX red | EX words | ns x | red x | words x | +red | +words | Elixir side | Beamtalk compiles to |
|---|---|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|---|---|
| 0 | loop overhead (subtracted) | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | `baseline` (floor) | letrec loop, last threaded as a loop argument |
| 0b | timesRepeat: whose block assigns nothing | 16.9 | 3.02 | 2.00 | -0.06 | 0.00 | 0.00 | - | - | - | 3.02 | 2.00 | `baseline` (floor) | send(N, 'timesRepeat:', [fun]); Integer>>timesRepeat: dispatches ifTrue:ifFalse: per step |
| 13a | FFI call, integer result / direct call | 4.96 | 1.00 | 0.00 | 4.31 | 1.00 | 0.00 | 1.1 | 1.0 | - | 0.00 | 0.00 | `direct_phash2` (equivalent) | direct erlang:phash2(A) in a try (BT-4485), behind an is_number/is_atom/is_pid argument guard: the spec proves the Integer result needs no coercion; errors go to ffi_call_raised/8 |
| 13b | FFI call, binary result, caller-typed / direct call | 19.6 | 1.01 | 3.00 | 10.4 | 1.00 | 3.00 | 1.9 | 1.0 | 1.0 | 0.01 | 0.00 | `direct_integer_to_binary` (equivalent) | direct erlang:integer_to_binary(A) in a try (BT-4755), behind an is_number/is_atom/is_pid argument guard: the spec's binary() result (String \| Binary) needs no coercion; errors go to ffi_call_raised/8 |
| 13e | FFI call, binary argument, integer result / direct call | 9.85 | 1.00 | 0.00 | 8.99 | 1.00 | 0.00 | 1.1 | 1.0 | - | 0.00 | 0.00 | `direct_phash2` (equivalent) | direct erlang:phash2(S) in a try (BT-4759), behind an is_number/is_atom/is_pid/is_binary argument guard: the raw Binary argument passes is_binary and needs no unwrap_string_args (a tagged String literal would fail the guard and take the direct_call/4 fallback); errors go to ffi_call_raised/8 |
| 13c | FFI call, {ok, V} result / direct call | 68.0 | 4.10 | 10.0 | 7.58 | 1.00 | 3.00 | 9.0 | 4.1 | 3.3 | 3.09 | 7.00 | `direct_maps_find` (equivalent) | direct maps:find(K, D) in a try (BT-4770), behind an is_number/is_atom/is_pid argument guard (plus is_map for the Dictionary D): the {ok, V} result is wrapped to Result inline (beamtalk_result:from_tagged_tuple/1, ADR 0076); errors go to ffi_call_raised/8 |
| 13d | FFI call, ok-atom result / apply | 47.2 | 5.06 | 7.00 | 1.62 | 2.00 | 0.00 | 29.1 | 2.5 | - | 3.06 | 7.00 | `apply_ffi_ok` (equivalent) | direct vs_ffi:ffi_ok() in a try (BT-4770): the package's own native/ spec proves the bare ok, wrapped to Result inline; errors go to ffi_call_raised/8 |
| 16a | async actor start: spawnMonitoredAsync + continueWith: #run + stopWith: + DOWN / GenServer async start + handle_continue + stop | 8239 | 41.2 | 42.0 | 1009 | 20.1 | 21.0 | 8.2 | 2.1 | 2.0 | 21.1 | 21.0 | `gen_async_run` (equivalent) | VbRunner spawnMonitoredAsync -> beamtalk_actor_ffi:doSpawnMonitoredAsync (spawn_opt monitor, enter_loop, initialize, handle_continue #run, stopWith:); the caller waits for the DOWN (BT-4845) |
| 16b | as 16a, spawnMonitoredAsyncWith: / GenServer async start + handle_continue + stop | 8253 | 41.2 | 42.0 | 1019 | 20.1 | 21.0 | 8.1 | 2.1 | 2.0 | 21.1 | 21.0 | `gen_async_run` (equivalent) | as 16a through spawnMonitoredAsyncWith: |
| 16c | plain Actor spawn + stop / GenServer.start + stop | 8631 | 97.3 | 144 | 2128 | 73.2 | 83.0 | 4.1 | 1.3 | 1.7 | 24.1 | 60.9 | `gen_start_stop` (equivalent) | VbCounter spawn (synchronous start, init ack) + stop |
| 16d | 100 async actor starts in flight, then all DOWNs / 100 GenServer async starts | 296655 | 4389 | 4486 | 112100 | 3042 | 2300 | 2.6 | 1.4 | 2.0 | 1347 | 2185 | `gen_async_run_batch` (equivalent) | as 16a, but 100 actors are started before any DOWN is awaited (one operation is the batch) |

### Elixir alternates (net ns / red / words)

| Row | Elixir | Kind | ns | red | words |
|---|---|---|--:|--:|--:|
| 0 | `baseline` | floor | 0.00 | 0.00 | 0.00 |
| 0b | `baseline` | floor | -0.06 | 0.00 | 0.00 |
| 13a | `direct_phash2` | equivalent | 4.31 | 1.00 | 0.00 |
| 13a | `apply_phash2` | equivalent | 4.66 | 1.00 | 0.00 |
| 13b | `direct_integer_to_binary` | equivalent | 10.4 | 1.00 | 3.00 |
| 13b | `apply_integer_to_binary` | equivalent | 10.7 | 1.00 | 3.00 |
| 13e | `direct_phash2` | equivalent | 8.99 | 1.00 | 0.00 |
| 13e | `apply_phash2` | equivalent | 8.97 | 1.00 | 0.00 |
| 13c | `direct_maps_find` | equivalent | 7.58 | 1.00 | 3.00 |
| 13c | `apply_maps_find` | equivalent | 7.39 | 1.00 | 3.00 |
| 13d | `apply_ffi_ok` | equivalent | 1.62 | 2.00 | 0.00 |
| 16a | `gen_async_run` | equivalent | 1009 | 20.1 | 21.0 |
| 16a | `gen_start_monitor_run` | equivalent | 1506 | 35.3 | 55.0 |
| 16a | `spawn_monitor_exit` | floor | 718 | 10.0 | 17.0 |
| 16b | `gen_async_run` | equivalent | 1019 | 20.1 | 21.0 |
| 16b | `gen_start_monitor_run` | equivalent | 1467 | 35.3 | 55.0 |
| 16b | `spawn_monitor_exit` | floor | 711 | 10.0 | 17.0 |
| 16c | `gen_start_stop` | equivalent | 2128 | 73.2 | 83.0 |
| 16d | `gen_async_run_batch` | equivalent | 112100 | 3042 | 2300 |
| 16d | `spawn_monitor_batch` | floor | 105392 | 2145 | 1900 |

### Raw (not net): baseline and caller-only share

| Row | Side | Fun | ns | red | words | caller red | caller words |
|---|---|---|--:|--:|--:|--:|--:|
| 0 | bt | baseline: | 0.77 | 1.00 | 0.00 | 1.00 | 0.00 |
| 0 | ex | baseline | 0.75 | 1.00 | 0.00 | 1.00 | 0.00 |
| 0b | bt | loopNoAssign: | 17.7 | 4.02 | 2.00 | 4.02 | 2.00 |
| 0b | ex | baseline | 0.69 | 1.00 | 0.00 | 1.00 | 0.00 |
| 13a | bt | ffiInt:a: | 5.72 | 2.00 | 0.00 | 2.00 | 0.00 |
| 13a | ex | apply_phash2 | 5.41 | 2.00 | 0.00 | 2.00 | 0.00 |
| 13a | ex | direct_phash2 | 5.06 | 2.00 | 0.00 | 2.00 | 0.00 |
| 13b | bt | ffiBinary:a: | 20.3 | 2.01 | 3.00 | 2.01 | 3.00 |
| 13b | ex | apply_integer_to_binary | 11.5 | 2.00 | 3.00 | 2.00 | 3.00 |
| 13b | ex | direct_integer_to_binary | 11.2 | 2.00 | 3.00 | 2.00 | 3.00 |
| 13c | bt | ffiOkTuple:d: | 68.8 | 5.10 | 10.0 | 5.10 | 10.0 |
| 13c | ex | apply_maps_find | 8.14 | 2.00 | 3.00 | 2.00 | 3.00 |
| 13c | ex | direct_maps_find | 8.33 | 2.00 | 3.00 | 2.00 | 3.00 |
| 13d | bt | ffiOk: | 48.0 | 6.06 | 7.00 | 6.06 | 7.00 |
| 13d | ex | apply_ffi_ok | 2.37 | 3.00 | 0.00 | 3.00 | 0.00 |
| 13e | bt | ffiBinaryArg:s: | 10.6 | 2.00 | 0.00 | 2.00 | 0.00 |
| 13e | ex | apply_phash2 | 9.72 | 2.00 | 0.00 | 2.00 | 0.00 |
| 13e | ex | direct_phash2 | 9.75 | 2.00 | 0.00 | 2.00 | 0.00 |
| 16a | bt | asyncStartRun: | 8240 | 42.2 | 42.0 | 42.2 | 42.0 |
| 16a | ex | gen_async_run | 1010 | 21.1 | 21.0 | 21.1 | 21.0 |
| 16a | ex | gen_start_monitor_run | 1506 | 36.3 | 55.0 | 36.3 | 55.0 |
| 16a | ex | spawn_monitor_exit | 719 | 11.0 | 17.0 | 11.0 | 17.0 |
| 16b | bt | asyncStartRunWith: | 8254 | 42.2 | 42.0 | 42.2 | 42.0 |
| 16b | ex | gen_async_run | 1019 | 21.1 | 21.0 | 21.1 | 21.0 |
| 16b | ex | gen_start_monitor_run | 1468 | 36.3 | 55.0 | 36.3 | 55.0 |
| 16b | ex | spawn_monitor_exit | 712 | 11.0 | 17.0 | 11.0 | 17.0 |
| 16c | bt | spawnStop: | 8632 | 98.3 | 144 | 98.3 | 144 |
| 16c | ex | gen_start_stop | 2128 | 74.2 | 83.0 | 74.2 | 83.0 |
| 16d | bt | asyncStartBatch: | 296656 | 4390 | 4486 | 4389 | 4486 |
| 16d | ex | gen_async_run_batch | 112101 | 3043 | 2300 | 3043 | 2300 |
| 16d | ex | spawn_monitor_batch | 105393 | 2146 | 1900 | 2146 | 1900 |

## Rows 16a-16d, GC trace off (`VS_BENCH_NO_TRACE=1`; reductions and words not meaningful)

### Results (median of rounds, net of each side's loop baseline)

| Row | Operation | BT ns | BT red | BT words | EX ns | EX red | EX words | ns x | red x | words x | +red | +words | Elixir side | Beamtalk compiles to |
|---|---|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|---|---|
| 0 | loop overhead (subtracted) | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | `baseline` (floor) | letrec loop, last threaded as a loop argument |
| 16a | async actor start: spawnMonitoredAsync + continueWith: #run + stopWith: + DOWN / GenServer async start + handle_continue + stop | 2963 | 41.2 | 0.01 | 792 | 20.1 | 0.07 | 3.7 | 2.1 | - | 21.1 | -0.06 | `gen_async_run` (equivalent) | VbRunner spawnMonitoredAsync -> beamtalk_actor_ffi:doSpawnMonitoredAsync (spawn_opt monitor, enter_loop, initialize, handle_continue #run, stopWith:); the caller waits for the DOWN (BT-4845) |
| 16b | as 16a, spawnMonitoredAsyncWith: / GenServer async start + handle_continue + stop | 2938 | 41.2 | 0.01 | 783 | 20.1 | 0.07 | 3.8 | 2.1 | - | 21.1 | -0.06 | `gen_async_run` (equivalent) | as 16a through spawnMonitoredAsyncWith: |
| 16c | plain Actor spawn + stop / GenServer.start + stop | 3382 | 97.3 | 0.03 | 1647 | 73.2 | 0.14 | 2.1 | 1.3 | - | 24.1 | -0.12 | `gen_start_stop` (equivalent) | VbCounter spawn (synchronous start, init ack) + stop |
| 16d | 100 async actor starts in flight, then all DOWNs / 100 GenServer async starts | 169865 | 4320 | 23.9 | 91407 | 3203 | 17.7 | 1.9 | 1.3 | 1.3 | 1117 | 6.14 | `gen_async_run_batch` (equivalent) | as 16a, but 100 actors are started before any DOWN is awaited (one operation is the batch) |

### Elixir alternates (net ns / red / words)

| Row | Elixir | Kind | ns | red | words |
|---|---|---|--:|--:|--:|
| 0 | `baseline` | floor | 0.00 | 0.00 | 0.00 |
| 16a | `gen_async_run` | equivalent | 792 | 20.1 | 0.07 |
| 16a | `gen_start_monitor_run` | equivalent | 960 | 35.3 | 0.08 |
| 16a | `spawn_monitor_exit` | floor | 554 | 10.0 | 0.23 |
| 16b | `gen_async_run` | equivalent | 783 | 20.1 | 0.07 |
| 16b | `gen_start_monitor_run` | equivalent | 939 | 35.3 | 0.08 |
| 16b | `spawn_monitor_exit` | floor | 523 | 10.0 | 0.23 |
| 16c | `gen_start_stop` | equivalent | 1647 | 73.2 | 0.14 |
| 16d | `gen_async_run_batch` | equivalent | 91407 | 3203 | 17.7 |
| 16d | `spawn_monitor_batch` | floor | 79721 | 2130 | 9.47 |

### Raw (not net): baseline and caller-only share

| Row | Side | Fun | ns | red | words | caller red | caller words |
|---|---|---|--:|--:|--:|--:|--:|
| 0 | bt | baseline: | 0.76 | 1.00 | 0.00 | 1.00 | 0.00 |
| 0 | ex | baseline | 0.80 | 1.00 | 0.00 | 1.00 | 0.00 |
| 16a | bt | asyncStartRun: | 2964 | 42.2 | 0.01 | 42.2 | 0.01 |
| 16a | ex | gen_async_run | 793 | 21.1 | 0.07 | 21.1 | 0.07 |
| 16a | ex | gen_start_monitor_run | 961 | 36.3 | 0.08 | 36.3 | 0.08 |
| 16a | ex | spawn_monitor_exit | 555 | 11.0 | 0.23 | 11.0 | 0.23 |
| 16b | bt | asyncStartRunWith: | 2939 | 42.2 | 0.01 | 42.2 | 0.01 |
| 16b | ex | gen_async_run | 783 | 21.1 | 0.07 | 21.1 | 0.07 |
| 16b | ex | gen_start_monitor_run | 940 | 36.3 | 0.08 | 36.3 | 0.08 |
| 16b | ex | spawn_monitor_exit | 524 | 11.0 | 0.23 | 11.0 | 0.23 |
| 16c | bt | spawnStop: | 3383 | 98.3 | 0.03 | 98.3 | 0.03 |
| 16c | ex | gen_start_stop | 1648 | 74.2 | 0.14 | 74.2 | 0.14 |
| 16d | bt | asyncStartBatch: | 169866 | 4321 | 23.9 | 4321 | 23.9 |
| 16d | ex | gen_async_run_batch | 91408 | 3204 | 17.8 | 3204 | 17.8 |
| 16d | ex | spawn_monitor_batch | 79722 | 2131 | 9.47 | 2131 | 9.47 |
