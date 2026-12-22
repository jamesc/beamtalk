# BT-6691: keyword constructor of an indirect Value (row 2e), before

Measured on main at `1124c5c`. `just bench-vs-elixir bench 7 2b,2e`, `BEAMTALK=target/debug/beamtalk`, 4-vCPU cloud container. Row 2b is the direct Value constructor, for comparison. Compare times only between the two bt6691 files; calls, reductions and words are exact.

* otp 28, erts 16.4, elixir 1.20.1, schedulers 4
* load average: 01:00:49 up 11 min,  0 user,  load average: 3.34, 3.72, 2.25
* beamtalk BEAM profile: optimized (beamtalk build --optimize)
* rounds 7
* load average after: 01:00:51 up 11 min,  0 user,  load average: 3.16, 3.67, 2.24

### Results (median of rounds, net of each side's loop baseline)

| Row | Operation | BT ns | BT red | BT words | EX ns | EX red | EX words | ns x | red x | words x | +red | +words | Elixir side | Beamtalk compiles to |
|---|---|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|---|---|
| 0 | loop overhead (subtracted) | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | `baseline` (floor) | letrec loop, last threaded as a loop argument |
| 2b | construct: VbPoint x: a y: 4 / %Point{x: a, y: 4} | 46.0 | 3.04 | 6.00 | 8.39 | 0.04 | 6.00 | 5.5 | - | 1.0 | 3.00 | 0.00 | `construct` (equivalent) | whereis_class + class_send: gen_server:call into the VbPoint class process |
| 2e | keyword construct, indirect user Value: VbLeaf w: a / %Point{x: a, y: 4} | 220 | 14.2 | 29.0 | 8.25 | 0.04 | 6.00 | 26.7 | - | 4.8 | 14.2 | 23.0 | `construct` (equivalent) | guarded direct keyword constructor: one persistent_term:get of the static call key, then VbLeaf:'w:'(ClassRef, A) (BT-4132) |

### Elixir alternates (net ns / red / words)

| Row | Elixir | Kind | ns | red | words |
|---|---|---|--:|--:|--:|
| 0 | `baseline` | floor | 0.00 | 0.00 | 0.00 |
| 2b | `construct` | equivalent | 8.39 | 0.04 | 6.00 |
| 2e | `construct` | equivalent | 8.25 | 0.04 | 6.00 |

### Raw (not net): baseline and caller-only share

| Row | Side | Fun | ns | red | words | caller red | caller words |
|---|---|---|--:|--:|--:|--:|--:|
| 0 | bt | baseline: | 1.75 | 1.00 | 0.00 | 1.00 | 0.00 |
| 0 | ex | baseline | 1.95 | 1.00 | 0.00 | 1.00 | 0.00 |
| 2b | bt | construct:a: | 47.8 | 4.04 | 6.00 | 4.04 | 6.00 |
| 2b | ex | construct | 10.3 | 1.04 | 6.00 | 1.04 | 6.00 |
| 2e | bt | constructLeaf:a: | 222 | 15.2 | 29.0 | 15.2 | 29.0 |
| 2e | ex | construct | 10.2 | 1.04 | 6.00 | 1.04 | 6.00 |

### Calls per operation (`profile 7 2b,2e`)

#### 2b construct: VbPoint x: a y: 4 / %Point{x: a, y: 4}

Beamtalk `construct:a:`:

```
3.0 calls/op to 3 distinct functions
    1.00  bt@vs_elixir_bench@vb_bench:-class_construct:a:/3-repeat/2-0-/4
    1.00  persistent_term:get/2
    1.00  bt@vs_elixir_bench@vb_point:class_x:y:/3
```

Elixir `construct`:

```
1.0 calls/op to 1 distinct functions
    1.00  Elixir.VeBench:construct_loop/4
```

#### 2e keyword construct, indirect user Value: VbLeaf w: a / %Point{x: a, y: 4}

Beamtalk `constructLeaf:a:`:

```
12.0 calls/op to 9 distinct functions
    3.00  persistent_term:get/2
    2.00  maps:merge/2
    1.00  bt@vs_elixir_bench@vb_bench:-class_constructLeaf:a:/3-repeat/2-0-/4
    1.00  erlang:function_exported/3
    1.00  bt@vs_elixir_bench@vb_leaf:new/0
    1.00  bt@vs_elixir_bench@vb_leaf:class_w:/2
    1.00  bt@vs_elixir_bench@vb_leaf:__new_unchecked/1
    1.00  bt@vs_elixir_bench@vb_base:new/0
    1.00  beamtalk_class_instantiation:new_declared/4
```

Elixir `construct`:

```
1.0 calls/op to 1 distinct functions
    1.00  Elixir.VeBench:construct_loop/4
```
