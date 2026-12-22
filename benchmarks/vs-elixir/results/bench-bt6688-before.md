# BT-6688: a caught raise (row 8b), before

Main at `f0718dd`. `just bench-vs-elixir bench 7 8a,8b`, `BEAMTALK=target/debug/beamtalk`, 4-vCPU cloud container, before and after measured back to back. This container is about 3x slower than the one behind `bench-main-ad7388a88.md` (row 8b before: 3234 ns here, 1060 ns there), so compare times only between the two bt6688 files; calls, reductions and words are exact.

* otp 28, erts 16.4, elixir 1.20.1, schedulers 4
* load average: 23:38:40 up 14 min,  0 user,  load average: 1.57, 2.85, 2.22
* beamtalk BEAM profile: optimized (beamtalk build --optimize)
* rounds 7
* load average after: 23:38:44 up 14 min,  0 user,  load average: 1.53, 2.82, 2.22

### Results (median of rounds, net of each side's loop baseline)

| Row | Operation | BT ns | BT red | BT words | EX ns | EX red | EX words | ns x | red x | words x | +red | +words | Elixir side | Beamtalk compiles to |
|---|---|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|---|---|
| 0 | loop overhead (subtracted) | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | `baseline` (floor) | letrec loop, last threaded as a loop argument |
| 8a | on: Error do: without a raise / try-rescue | 68.5 | 3.00 | 0.00 | 2.61 | 0.00 | 0.00 | 26.3 | - | - | 3.00 | 0.00 | `try_no_raise` (equivalent) | `Error` class ref built per entry (whereis_class + module_name gen_server:call), class_vars snapshot, try |
| 8b | on: Error do: with a raise / raise-rescue | 3234 | 107 | 836 | 173 | 13.1 | 36.0 | 18.7 | 8.2 | 23.2 | 94.0 | 800 | `try_raise` (equivalent) | as 8a + `Error signal:` raised in the caller behind its caller-safe raise key (one persistent_term read, BT-4270), wrapped and class-matched; frames built only on read |

### Elixir alternates (net ns / red / words)

| Row | Elixir | Kind | ns | red | words |
|---|---|---|--:|--:|--:|
| 0 | `baseline` | floor | 0.00 | 0.00 | 0.00 |
| 8a | `try_no_raise` | equivalent | 2.61 | 0.00 | 0.00 |
| 8b | `try_raise` | equivalent | 173 | 13.1 | 36.0 |

### Raw (not net): baseline and caller-only share

| Row | Side | Fun | ns | red | words | caller red | caller words |
|---|---|---|--:|--:|--:|--:|--:|
| 0 | bt | baseline: | 2.70 | 1.00 | 0.00 | 1.00 | 0.00 |
| 0 | ex | baseline | 3.03 | 1.00 | 0.00 | 1.00 | 0.00 |
| 8a | bt | onDoNoRaise: | 71.2 | 4.00 | 0.00 | 4.00 | 0.00 |
| 8a | ex | try_no_raise | 5.64 | 1.00 | 0.00 | 1.00 | 0.00 |
| 8b | bt | onDoRaise: | 3237 | 108 | 836 | 108 | 836 |
| 8b | ex | try_raise | 176 | 14.1 | 36.0 | 14.1 | 36.0 |

### Calls per operation (`profile 7 8b`, Beamtalk side)

```
69.0 calls/op to 29 distinct functions
    9.00  beamtalk_exception_handler:-capture_stacktrace/1-lc$^0/1-0-/1
    8.00  beamtalk_exception_handler:drop_frame_args/1
    5.00  ets:lookup/2
    5.00  beamtalk_hierarchy:walk_ancestors/4
    5.00  beamtalk_class_registry:-inherits_from/2-fun-0-/3
    5.00  beamtalk_class_metadata:visible_superclass/1
    3.00  beamtalk_hierarchy:walk_or_warn/4
    3.00  beamtalk_hierarchy:walk_ancestors/3
    3.00  beamtalk_class_registry:inherits_from/2
    2.00  beamtalk_exception_handler:matches_class/2
    2.00  beamtalk_exception_handler:is_exception_class/1
    2.00  beamtalk_exception_handler:exception_class/1
    1.00  bt@vs_elixir_bench@vb_bench:-class_onDoRaise:/2-repeat/2-0-/3
    1.00  persistent_term:get/2
    1.00  maps:remove/2
    1.00  erlang:whereis/1
    1.00  erlang:error/1
    1.00  bt@vs_elixir_bench@vb_bench:-class_onDoRaise:/2-anonymous-2-/1
    1.00  bt@vs_elixir_bench@vb_bench:-class_onDoRaise:/2-anonymous-1-/0
    1.00  beamtalk_exception_handler:to_message/1
    1.00  beamtalk_exception_handler:signal_message/3
    1.00  beamtalk_exception_handler:signal_message/2
    1.00  beamtalk_exception_handler:raise_signal/1
    1.00  beamtalk_exception_handler:matches_class_name/2
    1.00  beamtalk_exception_handler:keep_innermost_stacktrace/2
    1.00  beamtalk_exception_handler:ensure_wrapped/3
    1.00  beamtalk_exception_handler:class_to_kind/1
    1.00  beamtalk_exception_handler:class_signal_message/2
    1.00  beamtalk_exception_handler:capture_stacktrace/1
```

