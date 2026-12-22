# BT-6691: keyword constructor of an indirect Value (row 2e), after

Measured the change, on top of `1124c5c`. `just bench-vs-elixir bench 7 2b,2e`, `BEAMTALK=target/debug/beamtalk`, 4-vCPU cloud container. Row 2b is the direct Value constructor, for comparison. Compare times only between the two bt6691 files; calls, reductions and words are exact.

* otp 28, erts 16.4, elixir 1.20.1, schedulers 4
* load average: 01:07:35 up 17 min,  0 user,  load average: 2.61, 2.86, 2.30
* beamtalk BEAM profile: optimized (beamtalk build --optimize)
* rounds 7
* load average after: 01:07:36 up 17 min,  0 user,  load average: 2.64, 2.86, 2.31

### Results (median of rounds, net of each side's loop baseline)

| Row | Operation | BT ns | BT red | BT words | EX ns | EX red | EX words | ns x | red x | words x | +red | +words | Elixir side | Beamtalk compiles to |
|---|---|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|---|---|
| 0 | loop overhead (subtracted) | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | `baseline` (floor) | letrec loop, last threaded as a loop argument |
| 2b | construct: VbPoint x: a y: 4 / %Point{x: a, y: 4} | 45.3 | 3.04 | 6.00 | 4.88 | 0.05 | 6.00 | 9.3 | - | 1.0 | 2.99 | 0.00 | `construct` (equivalent) | whereis_class + class_send: gen_server:call into the VbPoint class process |
| 2e | keyword construct, indirect user Value: VbLeaf w: a / %Point{x: a, y: 4} | 34.2 | 5.03 | 6.00 | 5.71 | 0.05 | 6.00 | 6.0 | - | 1.0 | 4.98 | 0.00 | `construct` (equivalent) | guarded direct keyword constructor: one persistent_term:get of the static call key, then VbLeaf:'w:'(ClassRef, A) (BT-4132) |

### Elixir alternates (net ns / red / words)

| Row | Elixir | Kind | ns | red | words |
|---|---|---|--:|--:|--:|
| 0 | `baseline` | floor | 0.00 | 0.00 | 0.00 |
| 2b | `construct` | equivalent | 4.88 | 0.05 | 6.00 |
| 2e | `construct` | equivalent | 5.71 | 0.05 | 6.00 |

### Raw (not net): baseline and caller-only share

| Row | Side | Fun | ns | red | words | caller red | caller words |
|---|---|---|--:|--:|--:|--:|--:|
| 0 | bt | baseline: | 1.29 | 1.00 | 0.00 | 1.00 | 0.00 |
| 0 | ex | baseline | 1.29 | 1.00 | 0.00 | 1.00 | 0.00 |
| 2b | bt | construct:a: | 46.6 | 4.04 | 6.00 | 4.04 | 6.00 |
| 2b | ex | construct | 6.17 | 1.05 | 6.00 | 1.05 | 6.00 |
| 2e | bt | constructLeaf:a: | 35.4 | 6.03 | 6.00 | 6.03 | 6.00 |
| 2e | ex | construct | 7.00 | 1.05 | 6.00 | 1.05 | 6.00 |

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
4.0 calls/op to 4 distinct functions
    1.00  bt@vs_elixir_bench@vb_bench:-class_constructLeaf:a:/3-repeat/2-0-/4
    1.00  persistent_term:get/2
    1.00  bt@vs_elixir_bench@vb_leaf:class_w:/2
    1.00  bt@vs_elixir_bench@vb_base:new/0
```

Elixir `construct`:

```
1.0 calls/op to 1 distinct functions
    1.00  Elixir.VeBench:construct_loop/4
```

### Spread, on the final code

The table above predates the BT-6750 fix, which added one class check to every generated keyword constructor. The words, reductions and calls did not change. Times on this container are noisy, so row 2e was measured again on the final code, on a restarted machine.

Four more `bench 15 2b,2e` runs, net ns:

| Run | 2b | 2e |
|---|--:|--:|
| 1 | 47.8 | 68.1 |
| 2 | 35.7 | 66.9 |
| 3 | 47.0 | 73.0 |
| 4 | 42.2 | 52.9 |

The same compiled modules, timed alternately in one VM (median of 11 rounds of 2M calls, loop included, two runs):

| | direct Value (`VbPoint`) | indirect Value (`VbLeaf`) | ratio |
|---|--:|--:|--:|
| constructor called directly | 20.1 / 20.3 | 22.3 / 21.9 | 1.1 |
| through the `vb_bench` loop | 33.9 / 37.9 | 43.2 / 43.1 | 1.1 to 1.3 |
