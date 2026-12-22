# BT-6688: a caught raise (row 8b), after

The BT-6688 change on main at `f0718dd`. `just bench-vs-elixir bench 7 8a,8b`, `BEAMTALK=target/debug/beamtalk`, 4-vCPU cloud container, before and after measured back to back. This container is about 3x slower than the one behind `bench-main-ad7388a88.md` (row 8b before: 3234 ns here, 1060 ns there), so compare times only between the two bt6688 files; calls, reductions and words are exact.

* otp 28, erts 16.4, elixir 1.20.1, schedulers 4
* load average: 23:38:20 up 14 min,  0 user,  load average: 1.44, 2.91, 2.23
* beamtalk BEAM profile: optimized (beamtalk build --optimize)
* rounds 7
* load average after: 23:38:21 up 14 min,  0 user,  load average: 1.44, 2.91, 2.23

### Results (median of rounds, net of each side's loop baseline)

| Row | Operation | BT ns | BT red | BT words | EX ns | EX red | EX words | ns x | red x | words x | +red | +words | Elixir side | Beamtalk compiles to |
|---|---|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|---|---|
| 0 | loop overhead (subtracted) | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | `baseline` (floor) | letrec loop, last threaded as a loop argument |
| 8a | on: Error do: without a raise / try-rescue | 67.6 | 3.00 | 0.00 | 2.63 | 0.00 | 0.00 | 25.7 | - | - | 3.00 | 0.00 | `try_no_raise` (equivalent) | `Error` class ref built per entry (whereis_class + module_name gen_server:call), class_vars snapshot, try |
| 8b | on: Error do: with a raise / raise-rescue | 1035 | 34.7 | 148 | 208 | 13.1 | 36.0 | 5.0 | 2.6 | 4.1 | 21.6 | 112 | `try_raise` (equivalent) | as 8a + `Error signal:` raised in the caller behind its caller-safe raise key (one persistent_term read, BT-4270), wrapped and class-matched; frames built only on read |

### Elixir alternates (net ns / red / words)

| Row | Elixir | Kind | ns | red | words |
|---|---|---|--:|--:|--:|
| 0 | `baseline` | floor | 0.00 | 0.00 | 0.00 |
| 8a | `try_no_raise` | equivalent | 2.63 | 0.00 | 0.00 |
| 8b | `try_raise` | equivalent | 208 | 13.1 | 36.0 |

### Raw (not net): baseline and caller-only share

| Row | Side | Fun | ns | red | words | caller red | caller words |
|---|---|---|--:|--:|--:|--:|--:|
| 0 | bt | baseline: | 2.95 | 1.00 | 0.00 | 1.00 | 0.00 |
| 0 | ex | baseline | 2.87 | 1.00 | 0.00 | 1.00 | 0.00 |
| 8a | bt | onDoNoRaise: | 70.6 | 4.00 | 0.00 | 4.00 | 0.00 |
| 8a | ex | try_no_raise | 5.50 | 1.00 | 0.00 | 1.00 | 0.00 |
| 8b | bt | onDoRaise: | 1038 | 35.7 | 148 | 35.7 | 148 |
| 8b | ex | try_raise | 211 | 14.1 | 36.0 | 14.1 | 36.0 |

### Calls per operation (`profile 7 8b`, Beamtalk side)

```
25.0 calls/op to 19 distinct functions
    5.00  persistent_term:get/2
    3.00  beamtalk_exception_handler:has_frame_args/1
    1.00  bt@vs_elixir_bench@vb_bench:-class_onDoRaise:/2-repeat/2-0-/3
    1.00  erlang:whereis/1
    1.00  erlang:error/1
    1.00  bt@vs_elixir_bench@vb_bench:-class_onDoRaise:/2-anonymous-2-/1
    1.00  bt@vs_elixir_bench@vb_bench:-class_onDoRaise:/2-anonymous-1-/0
    1.00  beamtalk_exception_handler:to_message/1
    1.00  beamtalk_exception_handler:signal_message/3
    1.00  beamtalk_exception_handler:signal_message/2
    1.00  beamtalk_exception_handler:raise_signal/1
    1.00  beamtalk_exception_handler:matches_class/2
    1.00  beamtalk_exception_handler:keep_innermost_stacktrace/2
    1.00  beamtalk_exception_handler:exception_class/1
    1.00  beamtalk_exception_handler:ensure_wrapped/3
    1.00  beamtalk_exception_handler:class_to_kind/1
    1.00  beamtalk_exception_handler:class_signal_message/2
    1.00  beamtalk_exception_handler:capture_stacktrace/1
    1.00  beamtalk_class_derived_cache:inherits_from/2
```

