# After ADR 0167's stage 2, against `ad7388a88` (2026-12-25)

The gate of [ADR 0167](../../../docs/ADR/0167-remove-the-per-class-process.md) (BT-6715). "Before" is `ad7388a88`, the main of [`bench-main-ad7388a88.md`](bench-main-ad7388a88.md), where each class had a process. "Now" is main at `cbd8cdcc1`. Both ran in turn on one 4-vCPU cloud container (Intel Xeon, 2.3 GHz), because that file's times come from another machine, about three times as fast. Reductions and words can be compared with it directly.

The two builds are 4 days of work apart, so a difference is not always this ADR's: `on:do:` (8a, 8b), collections (6h to 6j, 11q, 11s) and class-side `super` (5e) changed in other work. Times here move by tens of percent between runs; reductions and words hardly move.

## The rows of the gate

`--layouts 5 bench 5`, three times per build, in turn: 15 layout runs each, lowest / median.

| Row | Operation | ns before | ns now | red before | red now |
|---|---|--:|--:|--:|--:|
| 14b | class reference | 14.3 / 21.0 | 0 / 0.1 | 1 | 0 |
| 3e | inherited class method | 270 / 362 | 16.0 / 21.5 | 25.1 | 3 |
| 12b | `isKindOf:` | 154 / 202 | 40.8 / 56.0 | 14.1 | 9.0 |
| 3d | class method, class in a variable | 226 / 255 | 210 / 229 | 27.0 | 20.1 |
| 3a | class method, `class sealed` | 16.5 / 22.5 | 15.0 / 17.7 | 3 | 3 |
| 3b | class method, sealed class | 19.0 / 24.3 | 16.6 / 21.5 | 3 | 3 |
| 3c | class method, open class | 22.9 / 28.9 | 15.8 / 24.2 | 3 | 3 |
| 16a | async actor start | 6,130 / 7,100 | 6,250 / 7,930 | 41.2 | 42.2 |
| 16b | the same with arguments | 6,250 / 7,500 | 6,290 / 7,550 | 41.2 | 42.2 |
| 16c | actor `spawn` and `stop` | 7,120 / 7,610 | 7,000 / 7,470 | 97.2 | 115 |
| 16d | 100 async starts in flight | 419,000 / 456,000 | 443,000 / 475,000 | 4,434 | 4,659 |
| 16e | `spawn`, class in a variable | 11,100 / 12,300 | 8,460 / 10,700 | 195 | 234 |

An actor start does a little more counted work than before (it reads its superclass chain from the class table, BT-7119), and takes about the same time.

`bench-dispatch time 9 c5` (a class method sent to a class in a variable): 27.0 reductions before, 20.1 now. The time is the same within the noise (lowest 218.5 and 215.7 ns).

## Typed sends are slower on purpose

A typed send to a class outside the standard library checks that the class is still in the module it was compiled against (BT-7099, [ADR 0166](../../../docs/ADR/0166-type-guided-guarded-sends.md)). That is one read of a `persistent_term` and one more reduction. Without it, such a send silently ran old code after a class moved. Same runs as above:

| Row | Operation | ns before | ns now | red before | red now |
|---|---|--:|--:|--:|--:|
| 1a | getter, sealed Value | 9.6 / 10.8 | 12.6 / 15.9 | 3 | 4 |
| 1b | getter, open Value | 9.2 / 11.3 | 12.6 / 15.9 | 3 | 4 |
| 1c | method, sealed Value | 10.2 / 14.1 | 12.9 / 15.5 | 3 | 4 |
| 4c | method, open Value | 9.7 / 11.5 | 13.2 / 17.5 | 3 | 4 |
| 5a | inherited method | 10.5 / 11.5 | 20.0 / 26.1 | 4 | 6 |

Row 5a pays twice: the send checks the class, and the class checks its superclass before it passes the call up.

## Every row

`bench 7`, twice per build, in turn; the median of the two. Built from `44ec58aa2`, the head of #7259 before its squash merge, which has the same code as `cbd8cdcc1` (only documentation differs). Geometric mean of now / before over the 86 rows with a time above 1 ns before: 0.77.

| Row | Operation | ns before | ns now | red before | red now | words before | words now | Elixir ns |
|---|---|--:|--:|--:|--:|--:|--:|--:|
| 0b | timesRepeat: whose block assigns nothing | 9.515 | 10.65 | 3.01 | 3.01 | 2 | 2 | -0.145 |
| 1a | getter on a sealed Value: p x / p.x | 11 | 17.1 | 3 | 4 | 0 | 0 | 3.675 |
| 1b | getter on an open Value: p x / p.x | 10.2 | 15.45 | 3 | 4 | 0 | 0 | 3.16 |
| 1c | method on a sealed Value: p sum / Point.sum(p) | 13.55 | 14.65 | 3 | 4 | 0 | 0 | 5.185 |
| 2a | functional update: p withX: 3 / %{p / x: 3} | 21.9 | 33.15 | 4.01 | 5.01 | 6 | 6 | 58.45 |
| 2b | construct: VbPoint x: a y: 4 / %Point{x: a, y: 4} | 41.6 | 35.5 | 3.03 | 3.03 | 6 | 6 | 6.245 |
| 2c | construct via new: VbPoint new: #{#x => a, #y => 4} / struct!(Point, % | 323 | 326 | 51.15 | 51.2 | 49 | 49 | 102.5 |
| 2d | construct an indirect stdlib Value: Bag new / MapSet.new() | 53.8 | 45.4 | 6 | 5 | 0 | 0 | 0.02 |
| 2e | keyword construct, indirect user Value: VbLeaf w: a / %Point{x: a, y:  | 181.5 | 40.5 | 14.2 | 6.03 | 29 | 6 | 6.445 |
| 3a | `class sealed` method, sealed class / Mod.fun(arg) | 47.6 | 21.8 | 3 | 3 | 0 | 0 | 2.79 |
| 3b | class method, sealed class / Mod.fun(arg) | 26.15 | 20.05 | 3 | 3 | 0 | 0 | 3.22 |
| 3c | class method, open class / Mod.fun(arg) | 29.7 | 19.9 | 3 | 3 | 0 | 0 | 3.285 |
| 3d | class method, class in a variable / mod.fun(arg) | 286.5 | 229.5 | 27 | 20.1 | 37 | 34 | 18.6 |
| 3e | inherited class method, open stateless subclass / Mod.fun(arg) | 358 | 21 | 25.1 | 3 | 34 | 0 | 3.125 |
| 3k | integer class-side constant: Errs protocolError / Mod.const() | 20.4 | 23.2 | 1 | 1 | 0 | 0 | 3.785 |
| 3l | string class-side constant: Errs name / Mod.const() | 36.15 | 36.15 | 1 | 1 | 0 | 0 | 3.1 |
| 3m | symbol class-side constant: Errs tag / Mod.const() | 28.15 | 28.65 | 1 | 1 | 0 | 0 | 3.125 |
| 4a | untyped receiver: o x / o.x | 89.7 | 81.05 | 6.02 | 6.02 | 4 | 4 | 3.525 |
| 4b | untyped receiver: o area / protocol | 81.6 | 70.65 | 6.02 | 6.02 | 4 | 4 | 21.2 |
| 4c | typed open Value: s area / Square.area(s) | 13.4 | 28.1 | 3 | 4 | 0 | 0 | 4.7 |
| 5a | inherited method: s base / defdelegate | 12.3 | 24.85 | 4 | 6 | 0 | 0 | 6.215 |
| 5b | self-send to inherited: s viaSelf / local call | 18.05 | 28.9 | 6 | 8 | 0 | 0 | 5.79 |
| 5d | super send: s base, the override calls super / defoverridable super | 104 | 136.5 | 17 | 18 | 8 | 8 | 5.33 |
| 5e | class-side super send: a class method calls super / defoverridable sup | 727.5 | 131 | 62.2 | 16.1 | 124 | 15 | 4.11 |
| 5c | runtime-resolved method: s hasField: #v / Map.has_key? | 90.85 | 101.7 | 6.02 | 6.02 | 4 | 4 | 7.72 |
| 6a | block value: x / fun.(x) | 8.985 | 8.76 | 2 | 2 | 0 | 0 | 2.93 |
| 6b | do: summing 100 elements / Enum.reduce | 748 | 668 | 302 | 302 | 0 | 0 | 330 |
| 6c | do: over 100, no assignment / Enum.each | 816.5 | 858 | 303 | 303 | 0 | 0 | 845 |
| 6d | collect: 100 elements / Enum.map | 923 | 586.5 | 403 | 403 | 200 | 200 | 1216 |
| 6e | inject:into: 100 elements / Enum.reduce | 702.5 | 721 | 302 | 302 | 0 | 0 | 303.5 |
| 6f | collect: writing an outer local, 100 elements / Enum.map_reduce | 1140 | 997 | 316 | 316 | 703 | 703 | 2627 |
| 6g | select: writing an outer local, 100 elements / Enum.reduce | 1327 | 1200 | 315 | 314 | 503 | 506 | 1265 |
| 6h | Dictionary collect: writing an outer local, 100 entries / Enum.reduce | 24780 | 19340 | 2742 | 2473 | 4506 | 3334 | 10370 |
| 6i | do: summing a Set of 100 / Enum.reduce over a MapSet | 10990 | 884.5 | 860 | 314 | 827 | 204 | 2380 |
| 6j | do: summing a Bag of 100 (50 distinct) / Enum.reduce over the counts | 13970 | 2416 | 1643 | 881 | 1536 | 608 | 1952 |
| 7a | actor sync read: c count / GenServer.call | 1948 | 1668 | 88.1 | 91.1 | 136 | 130 | 1164 |
| 7b | actor state update: c increment / GenServer.call | 2391 | 1880 | 91.1 | 94.1 | 150 | 142 | 1490 |
| 7c | actor cast: c increment! / GenServer.cast | 831.5 | 778.5 | 66.6 | 67.65 | 72 | 64 | 307.5 |
| 7d | actor method doing self hasField: / GenServer.call | 2201 | 2338 | 94.1 | 97.1 | 139 | 133 | 1094 |
| 7e | inherited actor method doing self increment / delegated GenServer.call | 2658 | 2715 | 145.5 | 149 | 205 | 193 | 1158 |
| 7f | actor method doing self increment / GenServer.call | 1887 | 2077 | 113 | 118 | 181 | 169 | 1284 |
| 7g | actor method reading two getters of a typed sealed Value / GenServer.c | 1694 | 1892 | 94.15 | 99.15 | 146 | 140 | 1095 |
| 8a | on: Error do: without a raise / try-rescue | 63.8 | 36.6 | 3 | 8.02 | 0 | 3 | 3.42 |
| 8b | on: Error do: with a raise / raise-rescue | 2038 | 655.5 | 102 | 39.8 | 830 | 151 | 111.8 |
| 9a | (Result ok: x) value / {:ok, x} match | 66.65 | 78.65 | 14.1 | 14.1 | 12 | 12 | 7.02 |
| 9b | r isOk / match?({:ok, _}, r) | 11.5 | 10.85 | 3 | 3 | 0 | 0 | 0.68 |
| 10a | Dictionary at:put: / Map.put | 45.7 | 38.25 | 4.03 | 4.03 | 10 | 10 | 15.5 |
| 10b | Dictionary at: / Map.get | 16.2 | 20 | 3 | 3 | 0 | 0 | 5.225 |
| 10c | List add: (100 elements) / l ++ [x] | 311 | 284.5 | 7.63 | 7.655 | 202 | 202 | 302 |
| 10d | List includes: (100 elements) / Enum.member? | 107 | 100 | 9 | 9 | 0 | 0 | 96.05 |
| 10e | String ++ / <> | 123.5 | 140.5 | 4.06 | 4.07 | 11 | 11 | 104.5 |
| 11a | 1 to: 100 do: summing / recursive sum | 238.5 | 220.5 | 102 | 102 | 7 | 7 | 149 |
| 11q | (1 to: 100) do: summing / recursive sum | 1756 | 268.5 | 412 | 103 | 255 | 7 | 151.5 |
| 11r | [i <= 100] whileTrue: summing / recursive sum | 1215 | 1064 | 304 | 304 | 8 | 8 | 158 |
| 11s | (1 to: 100) do:, no assignment / Enum.each | 7163 | 2074 | 988.5 | 589 | 681 | 99 | 824 |
| 11b | a + 1, a :: Integer / a + 1 | 0.745 | 0.48 | 0 | 0 | 0 | 0 | 0.375 |
| 11c | a + 1, a untyped / a + 1 | 7.285 | 7.44 | 0 | 0 | 0 | 0 | 0.685 |
| 11d | a > 0 ifTrue: [1] ifFalse: [2] / if | 7.515 | 7.04 | 0 | 0 | 0 | 0 | 0.94 |
| 11e | a < 10, a :: Integer / a < 10 | 7.375 | 7.17 | 0 | 0 | 0 | 0 | 0.275 |
| 11f | [a > i] whileTrue:, a :: Integer / recursion | 63.15 | 64.95 | 19 | 19 | 7 | 7 | 10.35 |
| 11g | a max: 3, a :: Integer / max(a, 3) | 16.2 | 14.9 | 4 | 4 | 0 | 0 | 0.205 |
| 11h | 5 < b, b untyped / 5 < b | 7.625 | 7.32 | 0 | 0 | 0 | 0 | 0.805 |
| 11i | a < b, both untyped / a < b | 8.175 | 7.545 | 0 | 0 | 0 | 0 | 1.09 |
| 11j | a < b, a :: Integer, b untyped / a < b | 7.655 | 7.795 | 0 | 0 | 0 | 0 | 0.945 |
| 11k | 5 + b, b untyped / 5 + b | 9.275 | 8.835 | 0 | 0 | 0 | 0 | -0.04 |
| 11m | "m" < b, b untyped / "m" < b | 17.35 | 17.25 | 0 | 0 | 0 | 0 | 13.3 |
| 11n | a < b, both untyped Strings / a < b | 40.75 | 42.55 | 10 | 10 | 2 | 2 | 1.63 |
| 11p | a < b, a :: String, b :: String / a < b | 8.375 | 7.96 | 0 | 0 | 0 | 0 | 2.205 |
| 11o | #m < b, b untyped / :m < b | 44.3 | 43.45 | 7.01 | 7.01 | 2 | 2 | 4.4 |
| 11l | actor method [0 < self.n] whileTrue: writing a field / GenServer.call | 2312 | 2010 | 96.9 | 99.4 | 220 | 202 | 1208 |
| 12a | p class / p.__struct__ | 67.3 | 38.85 | 1.02 | 6.02 | 4 | 3 | 3.965 |
| 12b | p isKindOf: VbPoint / is_struct(p, Point) | 198 | 60.1 | 14.1 | 9.03 | 15 | 6 | 2.845 |
| 12c | s isKindOf: String / is_binary(s) | 92 | 27.35 | 2 | 6.01 | 0 | 3 | 2.855 |
| 13a | FFI call, integer result / direct call | 16.2 | 17 | 1 | 1 | 0 | 0 | 11.75 |
| 13b | FFI call, binary result, caller-typed / direct call | 25.3 | 21.75 | 1 | 1 | 3 | 3 | 21.15 |
| 13e | FFI call, binary argument, integer result / direct call | 27.5 | 31 | 1 | 1 | 0 | 0 | 23.75 |
| 13c | FFI call, {ok, V} result / direct call | 34.8 | 33.75 | 4.06 | 4.07 | 10 | 10 | 12.8 |
| 13d | FFI call, ok-atom result / apply | 18.95 | 18.1 | 5.035 | 5.04 | 7 | 7 | 3.5 |
| 14a | typed Tuple at: / elem(t, 0) | 15.25 | 10.85 | 3 | 3 | 0 | 0 | 0.885 |
| 14b | class reference: last := VbPoint / Point | 23.95 | 0.415 | 1 | 0 | 0 | 0 | -0.035 |
| 15a | DynamicSupervisor startChild + terminateChild / start_child + terminat | 16830 | 15930 | 358 | 367 | 464 | 464 | 6380 |
| 15b | capped (maxChildren: 8) DynamicSupervisor startChild + terminateChild  | 21620 | 22020 | 426 | 435.5 | 597 | 597 | 7934 |
| 16a | async actor start: spawnMonitoredAsync + continueWith: #run + stopWith | 9436 | 9345 | 41.2 | 42.2 | 42 | 42 | 2035 |
| 16b | as 16a, spawnMonitoredAsyncWith: / GenServer async start + handle_cont | 7777 | 9547 | 41.2 | 42.2 | 42 | 42 | 2426 |
| 16c | plain Actor spawn + stop / GenServer.start + stop | 9111 | 9638 | 97.2 | 115 | 144 | 147 | 4531 |
| 16d | 100 async actor starts in flight, then all DOWNs / 100 GenServer async | 570100 | 594300 | 4118 | 4421 | 4486 | 4486 | 249300 |
| 16e | as 16c, the class in a variable / GenServer.start + stop | 13970 | 11250 | 195 | 234 | 243.5 | 208 | 3604 |

# The second full run of "now"

```text
# otp 28, erts 16.4, elixir 1.20.1, schedulers 4
# load average: 02:26:12 up  1:00,  0 user,  load average: 1.21, 1.44, 2.86
# beamtalk BEAM profile: optimized (beamtalk build --optimize)
# rounds 7
# load average after: 02:27:45 up  1:02,  0 user,  load average: 1.25, 1.39, 2.71
```

## Results (median of rounds, net of each side's loop baseline)

| Row | Operation | BT ns | BT red | BT words | EX ns | EX red | EX words | ns x | red x | words x | +red | +words | Elixir side | Beamtalk compiles to |
|---|---|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|---|---|
| 0 | loop overhead (subtracted) | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | `baseline` (floor) | letrec loop, last threaded as a loop argument |
| 0b | timesRepeat: whose block assigns nothing | 10.2 | 3.01 | 2.00 | 0.09 | 0.00 | 0.00 | - | - | - | 3.01 | 2.00 | `baseline` (floor) | send(N, 'timesRepeat:', [fun]); Integer>>timesRepeat: dispatches ifTrue:ifFalse: per step |
| 1a | getter on a sealed Value: p x / p.x | 16.8 | 4.00 | 0.00 | 3.78 | 0.00 | 0.00 | 4.4 | - | - | 4.00 | 0.00 | `getter_dot` (equivalent) | tag-guarded direct VbPoint:dispatch/3 (BT-4069); mismatch falls back to send/3 |
| 1b | getter on an open Value: p x / p.x | 14.7 | 4.00 | 0.00 | 3.52 | 0.00 | 0.00 | 4.2 | - | - | 4.00 | 0.00 | `getter_dot` (equivalent) | send(P, x, []) -> classify, tagged-map class lookup (ETS + cache), Mod:dispatch/3 (open receiver stays dynamic) |
| 1c | method on a sealed Value: p sum / Point.sum(p) | 13.6 | 4.00 | 0.00 | 4.89 | 2.00 | 0.00 | 2.8 | 2.0 | - | 2.00 | 0.00 | `point_sum` (equivalent) | send(P, sum, []), same path as 1a |
| 2a | functional update: p withX: 3 / %{p \| x: 3} | 31.7 | 5.01 | 6.00 | 61.5 | 0.00 | 6.00 | 0.5 | - | 1.0 | 5.01 | 0.00 | `with_x` (equivalent) | send(P, 'withX:', [3]), same path as 1a + maps:put |
| 2b | construct: VbPoint x: a y: 4 / %Point{x: a, y: 4} | 36.0 | 3.03 | 6.00 | 7.19 | 0.04 | 6.00 | 5.0 | - | 1.0 | 2.99 | 0.00 | `construct` (equivalent) | class_send by name: the constructor runs in the caller |
| 2c | construct via new: VbPoint new: #{#x => a, #y => 4} / struct!(Point, %{x: a, y: 4}) | 385 | 51.2 | 49.0 | 108 | 26.0 | 36.0 | 3.6 | 2.0 | 1.4 | 25.1 | 13.0 | `construct_map` (equivalent) | class_send('new:') -> direct constructor: VbPoint:new/1 in the caller -> check_init_args/5, declared fields from one {declared_fields, C} derived-cache hit (BT-4281) |
| 2d | construct an indirect stdlib Value: Bag new / MapSet.new() | 40.1 | 5.00 | 0.00 | 0.11 | 0.00 | 0.00 | - | - | - | 5.00 | 0.00 | `mapset_new` (equivalent) | guarded static `new` (BT-4409): one persistent_term:get of the class's static call key, its {bt@stdlib@bag, new, Tag} target matched in the map (BT-4442), then bt@stdlib@bag:new() in the caller (BT-4132 anchors indirect Values) |
| 2e | keyword construct, indirect user Value: VbLeaf w: a / %Point{x: a, y: 4} | 41.7 | 6.03 | 6.00 | 6.80 | 0.04 | 6.00 | 6.1 | - | 1.0 | 6.00 | 0.00 | `construct` (equivalent) | guarded direct keyword constructor: one persistent_term:get of the static call key, then VbLeaf:'w:'(ClassRef, A) (BT-4132), which matches VbBase:new() into one map literal (BT-6691) |
| 3a | `class sealed` method, sealed class / Mod.fun(arg) | 24.1 | 3.00 | 0.00 | 3.14 | 2.00 | 0.00 | 7.7 | 1.5 | - | 1.00 | 0.00 | `remote_call` (equivalent) | guarded direct call: one persistent_term:get of the class's static call key (an atom), its {Mod, Fun, Tag} target matched in the map to ClassRef (BT-4316, BT-4442), then Mod:'class_double:'(ClassRef, 21) |
| 3b | class method, sealed class / Mod.fun(arg) | 20.5 | 3.00 | 0.00 | 2.78 | 2.00 | 0.00 | 7.4 | 1.5 | - | 1.00 | 0.00 | `remote_call` (equivalent) | guarded direct call, as 3a: `class sealed` plays no part (ADR 0142, BT-4301) |
| 3c | class method, open class / Mod.fun(arg) | 18.0 | 3.00 | 0.00 | 3.53 | 2.00 | 0.00 | 5.1 | 1.5 | - | 1.00 | 0.00 | `remote_call` (equivalent) | guarded direct call, as 3a: open class (ADR 0142, BT-4301) |
| 3d | class method, class in a variable / mod.fun(arg) | 231 | 20.1 | 34.0 | 19.3 | 2.00 | 0.00 | 12.0 | 10.1 | - | 18.1 | 34.0 | `dyn_remote_call` (equivalent) | send(C, 'double:', [21]) -> class_send: runs in the caller (ADR 0142, BT-4300) |
| 3e | inherited class method, open stateless subclass / Mod.fun(arg) | 20.1 | 3.00 | 0.00 | 3.44 | 2.00 | 0.00 | 5.9 | 1.5 | - | 1.00 | 0.00 | `remote_call` (equivalent) | guarded direct call, as 3a: the defining class's function under the receiving class's static call key (BT-6690) |
| 3k | integer class-side constant: Errs protocolError / Mod.const() | 21.6 | 1.00 | 0.00 | 3.92 | 2.00 | 0.00 | 5.5 | 0.5 | - | -1.00 | 0.00 | `remote_const_int` (equivalent) | folded constant: one persistent_term:get of the class's static call key, its {constant_value, 1, Mod, Fun, Tag} key matched in the map, then the literal 1 in place (BT-4363) |
| 3l | string class-side constant: Errs name / Mod.const() | 37.1 | 1.00 | 0.00 | 3.58 | 2.00 | 0.00 | 10.4 | 0.5 | - | -1.00 | 0.00 | `remote_const_string` (equivalent) | folded constant, as 3k: the key and the hit arm carry the tagged {'beamtalk_string', <<...>>} term (BT-4504) |
| 3m | symbol class-side constant: Errs tag / Mod.const() | 24.4 | 1.00 | 0.00 | 3.61 | 2.00 | 0.00 | 6.7 | 0.5 | - | -1.00 | 0.00 | `remote_const_atom` (equivalent) | folded constant, as 3k: the key and the hit arm carry the atom (BT-4504) |
| 4a | untyped receiver: o x / o.x | 77.6 | 6.02 | 4.00 | 4.14 | 0.00 | 0.00 | 18.7 | - | - | 6.02 | 4.00 | `getter_dot` (equivalent) | send(O, x, []) -> classify, tagged-map class lookup (per-process memo, BT-4623), Mod:dispatch/3 (untyped receiver stays dynamic) |
| 4b | untyped receiver: o area / protocol | 63.5 | 6.02 | 4.00 | 20.2 | 7.00 | 0.00 | 3.1 | 0.9 | - | -0.98 | 4.00 | `protocol` (equivalent) | send(O, area, []), same path as 4a |
| 4c | typed open Value: s area / Square.area(s) | 21.5 | 4.00 | 0.00 | 3.85 | 2.00 | 0.00 | 5.6 | 2.0 | - | 2.00 | 0.00 | `square_area` (equivalent) | send(S, area, []), same path as 4a (open class stays dynamic) |
| 5a | inherited method: s base / defdelegate | 26.5 | 6.00 | 0.00 | 5.79 | 3.00 | 0.00 | 4.6 | 2.0 | - | 3.00 | 0.00 | `delegate` (equivalent) | send(S, base, []): VbSub:dispatch/3 misses, extensions lookup, VbBase:dispatch/3 |
| 5b | self-send to inherited: s viaSelf / local call | 26.5 | 8.00 | 0.00 | 6.35 | 4.00 | 0.00 | 4.2 | 2.0 | - | 4.00 | 0.00 | `delegate_via_self` (equivalent) | send(S, viaSelf, []), then `self base` is a second full send |
| 5d | super send: s base, the override calls super / defoverridable super | 141 | 18.0 | 8.00 | 5.63 | 3.00 | 0.00 | 25.1 | 6.0 | - | 15.0 | 8.00 | `super_override` (equivalent) | guarded direct call, then `super base` is beamtalk_dispatch:super_value/4 (hierarchy walk, owner memoised) |
| 5e | class-side super send: a class method calls super / defoverridable super | 118 | 16.1 | 15.0 | 4.16 | 3.00 | 0.00 | 28.2 | 5.4 | - | 13.1 | 15.0 | `super_module` (equivalent) | guarded direct call, then `super double:` is beamtalk_class_dispatch:class_super_dispatch/4 (metaclass chain walk, owner memoised) |
| 5c | runtime-resolved method: s hasField: #v / Map.has_key? | 96.4 | 6.02 | 4.00 | 7.97 | 0.00 | 0.00 | 12.1 | - | - | 6.02 | 4.00 | `has_key` (equivalent) | send(S, 'hasField:', [v]) -> beamtalk_reflection:has_field/2 |
| 6a | block value: x / fun.(x) | 8.24 | 2.00 | 0.00 | 2.73 | 2.00 | 0.00 | 3.0 | 1.0 | - | 0.00 | 0.00 | `fun_call` (equivalent) | is_function(Blk, 1) guard, then apply Blk(41) |
| 6b | do: summing 100 elements / Enum.reduce | 675 | 302 | 0.00 | 311 | 303 | 0.00 | 2.2 | 1.0 | - | -1.00 | 0.00 | `enum_reduce_sum` (equivalent) | lists:foldl over a fun whose accumulator is the bare `sum` (BT-4116); + with coercion try |
| 6c | do: over 100, no assignment / Enum.each | 866 | 303 | 0.00 | 849 | 303 | 0.00 | 1.0 | 1.0 | - | 0.00 | 0.00 | `enum_each` (equivalent) | is_list guard, lists:foreach(fun) |
| 6d | collect: 100 elements / Enum.map | 594 | 403 | 200 | 1180 | 404 | 200 | 0.5 | 1.0 | 1.0 | -1.02 | 0.00 | `enum_map` (equivalent) | is_list guard, lists:map(fun); * with is_number guard |
| 6e | inject:into: 100 elements / Enum.reduce | 739 | 302 | 0.00 | 291 | 303 | 0.00 | 2.5 | 1.0 | - | -1.00 | 0.00 | `enum_reduce_sum` (equivalent) | is_list guard, lists:foldl(fun); + with coercion try |
| 6f | collect: writing an outer local, 100 elements / Enum.map_reduce | 1024 | 316 | 703 | 2738 | 413 | 803 | 0.4 | 0.8 | 0.9 | -97.2 | -100.0 | `enum_map_counting` (equivalent) | is_list guard, lists:foldl(fun) carrying {AccList, Count}; the fold result is reversed |
| 6g | select: writing an outer local, 100 elements / Enum.reduce | 1174 | 314 | 506 | 1211 | 315 | 500 | 1.0 | 1.0 | 1.0 | -0.91 | 6.00 | `enum_filter_counting` (equivalent) | as 6f, the item or nothing added per call |
| 6h | Dictionary collect: writing an outer local, 100 entries / Enum.reduce | 17177 | 2471 | 3334 | 9624 | 1163 | 3714 | 1.8 | 2.1 | 0.9 | 1308 | -380 | `map_collect_counting` (equivalent) | is_list guard, keyed_foldl/5: maps:to_list pairs, the same fold fun, one {K, Item} recorded per call; maps:from_list |
| 6i | do: summing a Set of 100 / Enum.reduce over a MapSet | 851 | 314 | 204 | 2148 | 525 | 509 | 0.4 | 0.6 | 0.4 | -211 | -305 | `enum_reduce_sum` (equivalent) | lists:foldl as 6b over beamtalk_collection:to_list/1, the stored elements as they are (BT-6656; until then posted one by one through the mailbox by `Set>>do:`) |
| 6j | do: summing a Bag of 100 (50 distinct) / Enum.reduce over the counts | 2147 | 881 | 608 | 1798 | 664 | 357 | 1.2 | 1.3 | 1.7 | 218 | 251 | `counts_reduce_sum` (equivalent) | as 6i, the list built from the counts |
| 7a | actor sync read: c count / GenServer.call | 1677 | 91.1 | 129 | 1130 | 37.1 | 56.0 | 1.5 | 2.5 | 2.3 | 54.1 | 73.0 | `gen_call` (equivalent) | send(C, count, []) -> beamtalk_actor:sync_send, gen_server:call + telemetry/trace/ctx hooks both sides |
| 7b | actor state update: c increment / GenServer.call | 1925 | 94.1 | 141 | 1480 | 37.1 | 56.0 | 1.3 | 2.5 | 2.5 | 57.1 | 85.0 | `gen_update` (equivalent) | as 7a |
| 7c | actor cast: c increment! / GenServer.cast | 779 | 67.5 | 64.0 | 277 | 18.6 | 12.0 | 2.8 | 3.6 | 5.3 | 48.9 | 52.0 | `gen_cast` (equivalent) | beamtalk_message_dispatch:cast -> gen_server:cast + the same hooks |
| 7d | actor method doing self hasField: / GenServer.call | 2393 | 97.1 | 132 | 1077 | 37.1 | 56.0 | 2.2 | 2.6 | 2.4 | 60.0 | 76.0 | `gen_probe` (equivalent) | as 7a; in the actor `self hasField:` misses the module and walks the runtime method resolver |
| 7e | inherited actor method doing self increment / delegated GenServer.call | 2624 | 149 | 192 | 1174 | 42.1 | 56.0 | 2.2 | 3.6 | 3.4 | 107 | 136 | `gen_via_self` (equivalent) | as 7a; the subclass's dispatch/4 default arm takes the memoised inherited_target/2 verdict to the owner (BT-4280) |
| 7f | actor method doing self increment / GenServer.call | 1998 | 118 | 168 | 1147 | 41.1 | 56.0 | 1.7 | 2.9 | 3.0 | 77.0 | 112 | `gen_via_self` (equivalent) | as 7a; the self-send is a static call inside the class module |
| 7g | actor method reading two getters of a typed sealed Value / GenServer.call | 1757 | 99.2 | 139 | 1072 | 37.0 | 56.0 | 1.6 | 2.7 | 2.5 | 62.1 | 83.0 | `gen_sum_of` (equivalent) | as 7a; each `p x` is a tag + __is_slot/1-guarded maps:get with no cell bracket, the `+` a guarded BIF with none either (BT-4279) |
| 8a | on: Error do: without a raise / try-rescue | 35.6 | 8.02 | 3.00 | 3.28 | 0.00 | 0.00 | 10.9 | - | - | 8.02 | 3.00 | `try_no_raise` (equivalent) | the filter asks class_exists for `Error`, then try |
| 8b | on: Error do: with a raise / raise-rescue | 553 | 39.8 | 151 | 88.7 | 13.1 | 36.0 | 6.2 | 3.0 | 4.2 | 26.6 | 115 | `try_raise` (equivalent) | as 8a + `Error signal:` raised in the caller behind its caller-safe raise key (one persistent_term read, BT-4270), wrapped and class-matched; frames built only on read |
| 9a | (Result ok: x) value / {:ok, x} match | 67.8 | 14.1 | 12.0 | 7.68 | 2.02 | 3.00 | 8.8 | 7.0 | 4.0 | 12.1 | 9.00 | `ok_match` (equivalent) | class_send(Result, 'ok:') in the caller; `value` as a block-or-send case |
| 9b | r isOk / match?({:ok, _}, r) | 10.7 | 3.00 | 0.00 | 0.77 | 0.00 | 0.00 | 14.0 | - | - | 3.00 | 0.00 | `ok_is_ok` (equivalent) | tag-guarded direct Result:dispatch/3 (BT-4069); mismatch falls back to send/3 |
| 10a | Dictionary at:put: / Map.put | 37.0 | 4.03 | 10.0 | 17.4 | 1.01 | 6.00 | 2.1 | 4.0 | 1.7 | 3.03 | 4.00 | `map_put` (equivalent) | send(D, 'at:put:', ...) -> Dictionary:dispatch/3 -> maps:put |
| 10b | Dictionary at: / Map.get | 21.9 | 3.00 | 0.00 | 5.39 | 3.00 | 0.00 | 4.1 | 1.0 | - | 0.00 | 0.00 | `map_get` (equivalent) | send(D, 'at:', ...) -> Dictionary:dispatch/3 -> maps:get |
| 10c | List add: (100 elements) / l ++ [x] | 293 | 7.65 | 202 | 277 | 4.52 | 200 | 1.1 | 1.7 | 1.0 | 3.13 | 2.00 | `list_append` (equivalent) | send(L, 'add:', [7]) -> List primitive (++) |
| 10d | List includes: (100 elements) / Enum.member? | 101 | 9.00 | 0.00 | 97.2 | 8.00 | 0.00 | 1.0 | 1.1 | - | 1.00 | 0.00 | `list_member` (equivalent) | send(L, 'includes:', [50]) -> List primitive (lists:member) |
| 10e | String ++ / <> | 147 | 4.07 | 11.0 | 108 | 0.05 | 8.00 | 1.4 | - | 1.4 | 4.02 | 3.00 | `binary_concat` (equivalent) | is_list guard, iolist_to_binary([binary_to_list(S), binary_to_list("!")]) |
| 11a | 1 to: 100 do: summing / recursive sum | 230 | 102 | 7.00 | 173 | 102 | 0.00 | 1.3 | 1.0 | - | 0.03 | 7.00 | `sum_recursive` (equivalent) | letrec loop; + with is_number guard and coercion try |
| 11q | (1 to: 100) do: summing / recursive sum | 261 | 103 | 7.00 | 173 | 102 | 0.00 | 1.5 | 1.0 | - | 1.03 | 7.00 | `sum_recursive` (equivalent) | as 11a, no Interval: letrec loop over the integer bounds behind one persistent_term read (Interval>>do: / Integer>>to: not replaced); a refused bound or a replaced method runs a second loop over the list of the Interval sent for (BT-6689; until then Interval, to_list, foldl closure) |
| 11r | [i <= 100] whileTrue: summing / recursive sum | 996 | 304 | 8.00 | 173 | 102 | 0.00 | 5.8 | 3.0 | - | 202 | 8.00 | `sum_recursive` (equivalent) | letrec loop, sum and i threaded as loop arguments |
| 11s | (1 to: 100) do:, no assignment / Enum.each | 2057 | 589 | 99.0 | 760 | 454 | 3.00 | 2.7 | 1.3 | 33.0 | 135 | 96.0 | `each_range` (equivalent) | `Interval>>do:` -> Number>>runToBy:step:do:, a letrec loop with guarded BIFs and an is_function-guarded apply per element (BT-6656; until then a dispatched recursion per element) |
| 11b | a + 1, a :: Integer / a + 1 | 0.45 | 0.00 | 0.00 | 0.57 | 0.00 | 0.00 | 0.8 | - | - | 0.00 | 0.00 | `add` (equivalent) | erlang:'+'(A, 1) |
| 11c | a + 1, a untyped / a + 1 | 7.32 | 0.00 | 0.00 | 1.01 | 0.00 | 0.00 | 7.3 | - | - | 0.00 | 0.00 | `add` (equivalent) | is_number guard, erlang:'+' |
| 11d | a > 0 ifTrue: [1] ifFalse: [2] / if | 6.76 | 0.00 | 0.00 | 0.83 | 0.00 | 0.00 | 8.2 | - | - | 0.00 | 0.00 | `if_else` (equivalent) | send(Bool, 'ifTrue:ifFalse:', [fun, fun]) -> True:dispatch/3 |
| 11e | a < 10, a :: Integer / a < 10 | 6.98 | 0.00 | 0.00 | 0.73 | 0.00 | 0.00 | 9.5 | - | - | 0.00 | 0.00 | `less` (equivalent) | is_number guard (declared Integer, BT-4823), erlang:'<' |
| 11f | [a > i] whileTrue:, a :: Integer / recursion | 66.9 | 19.0 | 7.00 | 10.7 | 7.00 | 0.00 | 6.3 | 2.7 | - | 12.0 | 7.00 | `while_to` (equivalent) | letrec loop; is_number guard on the typed limit (BT-4823), its number arm an is_number(I) test (ADR 0116 addendum, BT-5210), erlang:'>'; else send_number_comparison/4 |
| 11g | a max: 3, a :: Integer / max(a, 3) | 14.7 | 4.00 | 0.00 | 0.15 | 0.00 | 0.00 | - | - | - | 4.00 | 0.00 | `max_of` (equivalent) | Number>>max: (self guarded: Number is not a proven class; the declared other is tested, BT-5210), erlang:'>' |
| 11h | 5 < b, b untyped / 5 < b | 7.24 | 0.00 | 0.00 | 0.11 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | `lit_less` (equivalent) | case is_number(B): erlang:'<'(5, B); else send_number_comparison(B, 'lessThanFromNumber:', [5], '<') (ADR 0116 addendum, BT-5210; the call arm gives the site a frame) |
| 11i | a < b, both untyped / a < b | 7.19 | 0.00 | 0.00 | 0.48 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | `less_ab` (equivalent) | is_number(A) -> is_number(B) ? erlang:'<'(A, B) : send_number_comparison/4; else send(A, '<', [B]) (BT-5210; no is_binary arm since BT-5261) |
| 11j | a < b, a :: Integer, b untyped / a < b | 6.85 | 0.00 | 0.00 | 1.08 | 0.00 | 0.00 | 6.4 | - | - | 0.00 | 0.00 | `less_ab` (equivalent) | as 11e, with B untyped: is_number guard on the declared-Integer A, its true arm is_number(B) ? erlang:'<'(A, B) : send_number_comparison/4 (BT-5210) |
| 11k | 5 + b, b untyped / 5 + b | 8.74 | 0.00 | 0.00 | 0.14 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | `lit_add` (equivalent) | erlang:'+'(5, B) in a try; on badarith an is_number(B) test then send_number_coercion/4 (the arithmetic reference the comparison addendum matches) |
| 11m | "m" < b, b untyped / "m" < b | 20.1 | 0.00 | 0.00 | 16.1 | 0.00 | 0.00 | 1.2 | - | - | 0.00 | 0.00 | `lit_str_less` (equivalent) | case is_record(B, beamtalk_string, 2): erlang:'<'("m", B); else erlang:error({beamtalk_ordering_type_error, "m", '<', B}) (BT-5213; frame-free) |
| 11n | a < b, both untyped Strings / a < b | 46.2 | 10.0 | 2.00 | 2.07 | 0.00 | 0.00 | 22.3 | - | - | 10.0 | 2.00 | `less_ab` (equivalent) | is_number(A) false for a tagged String: send(A, '<', [B]) -> String>>< body: is_record(B, beamtalk_string, 2) ? erlang:'<' : erlang:error({beamtalk_ordering_type_error, ...}) (BT-5213) |
| 11p | a < b, a :: String, b :: String / a < b | 7.61 | 0.00 | 0.00 | 2.63 | 0.00 | 0.00 | 2.9 | - | - | 0.00 | 0.00 | `less_ab` (equivalent) | is_record(A, beamtalk_string, 2) -> is_record(B, beamtalk_string, 2) ? erlang:'<'(A, B) : erlang:error({beamtalk_ordering_type_error, ...}); else send(A, '<', [B]) (BT-5261; inline, was a dispatch to String>><) |
| 11o | #m < b, b untyped / :m < b | 41.9 | 7.01 | 2.00 | 4.65 | 0.00 | 0.00 | 9.0 | - | - | 7.01 | 2.00 | `lit_sym_less` (equivalent) | send(A, '<', [B]) -> Symbol>>< body: is_atom(B) and not nil/true/false ? erlang:'<' : erlang:error({beamtalk_ordering_type_error, ...}) (BT-5213) |
| 11l | actor method [0 < self.n] whileTrue: writing a field / GenServer.call | 2155 | 99.5 | 201 | 1261 | 45.1 | 80.0 | 1.7 | 2.2 | 2.5 | 54.4 | 121 | `gen_spin` (equivalent) | as 7a; in the actor (cell mode, ADR 0156) the loop is a plain letrec whose condition and body are plain expressions in the loop function (`let _CondVal = <cond> in case _CondVal of ...`, `let _ = <body> in apply Loop ()`, BT-6136; no per-iteration fun), lowered in place, so each self.count access uses the inline cell form (erlang:get/put on '$bt_actor_state', maps:get/put on the cell's map) with no take() capture and no beamtalk_actor_state get/put per iteration (BT-6094); the condition 0 < self.count keeps the BT-4279 fast path is_number(Count) -> erlang:'<', else send_number_comparison/4 |
| 12a | p class / p.__struct__ | 39.1 | 6.02 | 3.00 | 3.77 | 0.00 | 0.00 | 10.4 | - | - | 6.02 | 3.00 | `struct_of` (equivalent) | typed receiver (BT-4127): a match on the map tag, class_exists/1 (one persistent_term read), then the class literal; untyped: beamtalk_primitive:class_of_object derived-cache hit |
| 12b | p isKindOf: VbPoint / is_struct(p, Point) | 49.7 | 9.03 | 6.00 | 3.27 | 0.00 | 0.00 | 15.2 | - | - | 9.03 | 6.00 | `is_struct_check` (equivalent) | class_exists/1 (one persistent_term read), then the map tagged exactly VbPoint: beamtalk_class_outside_object:is_set/1 (one more read) -> true; any other receiver: isKindOfNamed/2, one memoised lookup (BT-6998) |
| 12c | s isKindOf: String / is_binary(s) | 27.7 | 6.01 | 3.00 | 2.82 | 0.00 | 0.00 | 9.8 | - | - | 6.01 | 3.00 | `is_binary_check` (equivalent) | class_exists/1 (one persistent_term read), then the type test of String inline (BT-4764, BT-6998) |
| 13a | FFI call, integer result / direct call | 17.9 | 1.00 | 0.00 | 10.9 | 1.00 | 0.00 | 1.6 | 1.0 | - | 0.00 | 0.00 | `direct_phash2` (equivalent) | direct erlang:phash2(A) in a try (BT-4485), behind an is_number/is_atom/is_pid argument guard: the spec proves the Integer result needs no coercion; errors go to ffi_call_raised/8 |
| 13b | FFI call, binary result, caller-typed / direct call | 22.8 | 1.00 | 3.00 | 16.6 | 1.00 | 3.00 | 1.4 | 1.0 | 1.0 | 0.00 | 0.00 | `direct_integer_to_binary` (equivalent) | direct erlang:integer_to_binary(A) in a try (BT-4755), behind an is_number/is_atom/is_pid argument guard: the spec's binary() result (String \| Binary) needs no coercion; errors go to ffi_call_raised/8 |
| 13e | FFI call, binary argument, integer result / direct call | 31.0 | 1.00 | 0.00 | 25.0 | 1.00 | 0.00 | 1.2 | 1.0 | - | 0.00 | 0.00 | `direct_phash2` (equivalent) | direct erlang:phash2(S) in a try (BT-4759), behind an is_number/is_atom/is_pid/is_binary argument guard: the raw Binary argument passes is_binary and needs no unwrap_string_args (a tagged String literal would fail the guard and take the direct_call/4 fallback); errors go to ffi_call_raised/8 |
| 13c | FFI call, {ok, V} result / direct call | 30.8 | 4.07 | 10.0 | 12.4 | 1.00 | 3.00 | 2.5 | 4.1 | 3.3 | 3.07 | 7.00 | `direct_maps_find` (equivalent) | direct maps:find(K, D) in a try (BT-4770), behind an is_number/is_atom/is_pid argument guard (plus is_map for the Dictionary D): the {ok, V} result is wrapped to Result inline (beamtalk_result:from_tagged_tuple/1, ADR 0076); errors go to ffi_call_raised/8 |
| 13d | FFI call, ok-atom result / apply | 19.8 | 5.04 | 7.00 | 3.54 | 2.00 | 0.00 | 5.6 | 2.5 | - | 3.04 | 7.00 | `apply_ffi_ok` (equivalent) | direct vs_ffi:ffi_ok() in a try (BT-4770): the package's own native/ spec proves the bare ok, wrapped to Result inline; errors go to ffi_call_raised/8 |
| 14a | typed Tuple at: / elem(t, 0) | 10.2 | 3.00 | 0.00 | 1.56 | 0.00 | 0.00 | 6.6 | - | - | 3.00 | 0.00 | `tuple_elem` (equivalent) | is_tuple-guarded direct Tuple:dispatch/3 (BT-4294); 'at:' reads an in-range element inline (BT-4400) |
| 14b | class reference: last := VbPoint / Point | 0.27 | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | `module_ref` (equivalent) | literal {'$beamtalk_class', Name} (ADR 0167 section 2, BT-6713) |
| 15a | DynamicSupervisor startChild + terminateChild / start_child + terminate_child | 16466 | 367 | 464 | 6278 | 276 | 317 | 2.6 | 1.3 | 1.5 | 90.2 | 147 | `pool_start_terminate` (equivalent) | DynamicSupervisor:startChild -> beamtalk_supervisor:startChild (pool class + maxChildren read from the supervisor dictionary, supervisor:start_child, SupervisionChildAdded/ActorSpawned announcements skipped when no system-bus subscription can match (no matching subscriber)) + terminateChild |
| 15b | capped (maxChildren: 8) DynamicSupervisor startChild + terminateChild / max_children: 8 | 18643 | 435 | 597 | 8562 | 277 | 317 | 2.2 | 1.6 | 1.9 | 159 | 280 | `pool_start_terminate` (equivalent) | as 15a, with the atomic maxChildren cap: capacity token, monitor and slot release per child |
| 16a | async actor start: spawnMonitoredAsync + continueWith: #run + stopWith: + DOWN / GenServer async start + handle_continue + stop | 9882 | 42.2 | 42.0 | 1784 | 20.1 | 21.0 | 5.5 | 2.1 | 2.0 | 22.1 | 21.0 | `gen_async_run` (equivalent) | VbRunner spawnMonitoredAsync -> beamtalk_actor_ffi:doSpawnMonitoredAsync (spawn_opt monitor, enter_loop, initialize, handle_continue #run, stopWith:); the caller waits for the DOWN (BT-4845) |
| 16b | as 16a, spawnMonitoredAsyncWith: / GenServer async start + handle_continue + stop | 9607 | 42.2 | 42.0 | 2388 | 20.1 | 21.0 | 4.0 | 2.1 | 2.0 | 22.1 | 21.0 | `gen_async_run` (equivalent) | as 16a through spawnMonitoredAsyncWith: |
| 16c | plain Actor spawn + stop / GenServer.start + stop | 11121 | 115 | 147 | 3615 | 73.2 | 83.0 | 3.1 | 1.6 | 1.8 | 42.1 | 64.0 | `gen_start_stop` (equivalent) | VbCounter spawn (synchronous start, init ack) + stop |
| 16d | 100 async actor starts in flight, then all DOWNs / 100 GenServer async starts | 577713 | 4349 | 4486 | 241380 | 2900 | 2300 | 2.4 | 1.5 | 2.0 | 1449 | 2186 | `gen_async_run_batch` (equivalent) | as 16a, but 100 actors are started before any DOWN is awaited (one operation is the batch) |
| 16e | as 16c, the class in a variable / GenServer.start + stop | 13087 | 234 | 208 | 3679 | 73.2 | 83.0 | 3.6 | 3.2 | 2.5 | 161 | 125 | `gen_start_stop` (equivalent) | beamtalk_message_dispatch:send/3 -> beamtalk_class_dispatch:class_send/3, which starts the actor in the caller (ADR 0167) |

## Elixir alternates (net ns / red / words)

| Row | Elixir | Kind | ns | red | words |
|---|---|---|--:|--:|--:|
| 0 | `baseline` | floor | 0.00 | 0.00 | 0.00 |
| 0b | `baseline` | floor | 0.09 | 0.00 | 0.00 |
| 1a | `getter_dot` | equivalent | 3.78 | 0.00 | 0.00 |
| 1a | `getter_fun` | equivalent | 4.85 | 2.00 | 0.00 |
| 1a | `getter_match` | equivalent | 1.54 | 0.00 | 0.00 |
| 1b | `getter_dot` | equivalent | 3.52 | 0.00 | 0.00 |
| 1c | `point_sum` | equivalent | 4.89 | 2.00 | 0.00 |
| 2a | `with_x` | equivalent | 61.5 | 0.00 | 6.00 |
| 2b | `construct` | equivalent | 7.19 | 0.04 | 6.00 |
| 2c | `construct_map` | equivalent | 108 | 26.0 | 36.0 |
| 2c | `construct` | equivalent | 6.81 | 0.05 | 6.00 |
| 2d | `mapset_new` | equivalent | 0.11 | 0.00 | 0.00 |
| 2e | `construct` | equivalent | 6.80 | 0.04 | 6.00 |
| 3a | `remote_call` | equivalent | 3.14 | 2.00 | 0.00 |
| 3b | `remote_call` | equivalent | 2.78 | 2.00 | 0.00 |
| 3c | `remote_call` | equivalent | 3.53 | 2.00 | 0.00 |
| 3d | `dyn_remote_call` | equivalent | 19.3 | 2.00 | 0.00 |
| 3d | `remote_call` | equivalent | 4.02 | 2.00 | 0.00 |
| 3e | `remote_call` | equivalent | 3.44 | 2.00 | 0.00 |
| 3k | `remote_const_int` | equivalent | 3.92 | 2.00 | 0.00 |
| 3k | `module_attr_int` | equivalent | -0.29 | 0.00 | 0.00 |
| 3l | `remote_const_string` | equivalent | 3.58 | 2.00 | 0.00 |
| 3l | `module_attr_string` | equivalent | 0.08 | 0.00 | 0.00 |
| 3m | `remote_const_atom` | equivalent | 3.61 | 2.00 | 0.00 |
| 3m | `module_attr_atom` | equivalent | 0.10 | 0.00 | 0.00 |
| 4a | `getter_dot` | equivalent | 4.14 | 0.00 | 0.00 |
| 4b | `protocol` | equivalent | 20.2 | 7.00 | 0.00 |
| 4b | `apply3` | equivalent | 18.7 | 2.00 | 0.00 |
| 4b | `dyn_module` | equivalent | 18.0 | 2.00 | 0.00 |
| 4c | `square_area` | equivalent | 3.85 | 2.00 | 0.00 |
| 4c | `protocol` | equivalent | 20.4 | 7.00 | 0.00 |
| 5a | `delegate` | equivalent | 5.79 | 3.00 | 0.00 |
| 5b | `delegate_via_self` | equivalent | 6.35 | 4.00 | 0.00 |
| 5d | `super_override` | equivalent | 5.63 | 3.00 | 0.00 |
| 5e | `super_module` | equivalent | 4.16 | 3.00 | 0.00 |
| 5c | `has_key` | equivalent | 7.97 | 0.00 | 0.00 |
| 6a | `fun_call` | equivalent | 2.73 | 2.00 | 0.00 |
| 6b | `enum_reduce_sum` | equivalent | 311 | 303 | 0.00 |
| 6b | `lists_foldl` | equivalent | 329 | 302 | 0.00 |
| 6c | `enum_each` | equivalent | 849 | 303 | 0.00 |
| 6d | `enum_map` | equivalent | 1180 | 404 | 200 |
| 6e | `enum_reduce_sum` | equivalent | 291 | 303 | 0.00 |
| 6e | `lists_foldl` | equivalent | 459 | 302 | 0.00 |
| 6f | `enum_map_counting` | equivalent | 2738 | 413 | 803 |
| 6g | `enum_filter_counting` | equivalent | 1211 | 315 | 500 |
| 6h | `map_collect_counting` | equivalent | 9624 | 1163 | 3714 |
| 6i | `enum_reduce_sum` | equivalent | 2148 | 525 | 509 |
| 6j | `counts_reduce_sum` | equivalent | 1798 | 664 | 357 |
| 7a | `gen_call` | equivalent | 1130 | 37.1 | 56.0 |
| 7b | `gen_update` | equivalent | 1480 | 37.1 | 56.0 |
| 7c | `gen_cast` | equivalent | 277 | 18.6 | 12.0 |
| 7d | `gen_probe` | equivalent | 1077 | 37.1 | 56.0 |
| 7e | `gen_via_self` | equivalent | 1174 | 42.1 | 56.0 |
| 7f | `gen_via_self` | equivalent | 1147 | 41.1 | 56.0 |
| 7g | `gen_sum_of` | equivalent | 1072 | 37.0 | 56.0 |
| 8a | `try_no_raise` | equivalent | 3.28 | 0.00 | 0.00 |
| 8b | `try_raise` | equivalent | 88.7 | 13.1 | 36.0 |
| 9a | `ok_match` | equivalent | 7.68 | 2.02 | 3.00 |
| 9b | `ok_is_ok` | equivalent | 0.77 | 0.00 | 0.00 |
| 10a | `map_put` | equivalent | 17.4 | 1.01 | 6.00 |
| 10b | `map_get` | equivalent | 5.39 | 3.00 | 0.00 |
| 10c | `list_append` | equivalent | 277 | 4.52 | 200 |
| 10d | `list_member` | equivalent | 97.2 | 8.00 | 0.00 |
| 10e | `binary_concat` | equivalent | 108 | 0.05 | 8.00 |
| 11a | `sum_recursive` | equivalent | 173 | 102 | 0.00 |
| 11a | `sum_reduce_range` | equivalent | 746 | 252 | 0.00 |
| 11q | `sum_recursive` | equivalent | 173 | 102 | 0.00 |
| 11q | `sum_reduce_range` | equivalent | 653 | 252 | 0.00 |
| 11r | `sum_recursive` | equivalent | 173 | 102 | 0.00 |
| 11r | `sum_reduce_range` | equivalent | 684 | 252 | 0.00 |
| 11s | `each_range` | equivalent | 760 | 454 | 3.00 |
| 11b | `add` | equivalent | 0.57 | 0.00 | 0.00 |
| 11c | `add` | equivalent | 1.01 | 0.00 | 0.00 |
| 11d | `if_else` | equivalent | 0.83 | 0.00 | 0.00 |
| 11e | `less` | equivalent | 0.73 | 0.00 | 0.00 |
| 11f | `while_to` | equivalent | 10.7 | 7.00 | 0.00 |
| 11g | `max_of` | equivalent | 0.15 | 0.00 | 0.00 |
| 11h | `lit_less` | equivalent | 0.11 | 0.00 | 0.00 |
| 11i | `less_ab` | equivalent | 0.48 | 0.00 | 0.00 |
| 11j | `less_ab` | equivalent | 1.08 | 0.00 | 0.00 |
| 11k | `lit_add` | equivalent | 0.14 | 0.00 | 0.00 |
| 11m | `lit_str_less` | equivalent | 16.1 | 0.00 | 0.00 |
| 11n | `less_ab` | equivalent | 2.07 | 0.00 | 0.00 |
| 11p | `less_ab` | equivalent | 2.63 | 0.00 | 0.00 |
| 11o | `lit_sym_less` | equivalent | 4.65 | 0.00 | 0.00 |
| 11l | `gen_spin` | equivalent | 1261 | 45.1 | 80.0 |
| 12a | `struct_of` | equivalent | 3.77 | 0.00 | 0.00 |
| 12b | `is_struct_check` | equivalent | 3.27 | 0.00 | 0.00 |
| 12c | `is_binary_check` | equivalent | 2.82 | 0.00 | 0.00 |
| 13a | `direct_phash2` | equivalent | 10.9 | 1.00 | 0.00 |
| 13a | `apply_phash2` | equivalent | 12.1 | 1.00 | 0.00 |
| 13b | `direct_integer_to_binary` | equivalent | 16.6 | 1.00 | 3.00 |
| 13b | `apply_integer_to_binary` | equivalent | 21.5 | 1.00 | 3.00 |
| 13e | `direct_phash2` | equivalent | 25.0 | 1.00 | 0.00 |
| 13e | `apply_phash2` | equivalent | 27.7 | 1.00 | 0.00 |
| 13c | `direct_maps_find` | equivalent | 12.4 | 1.00 | 3.00 |
| 13c | `apply_maps_find` | equivalent | 10.5 | 1.00 | 3.00 |
| 13d | `apply_ffi_ok` | equivalent | 3.54 | 2.00 | 0.00 |
| 14a | `tuple_elem` | equivalent | 1.56 | 0.00 | 0.00 |
| 14b | `module_ref` | equivalent | 0.00 | 0.00 | 0.00 |
| 15a | `pool_start_terminate` | equivalent | 6278 | 276 | 317 |
| 15b | `pool_start_terminate` | equivalent | 8562 | 277 | 317 |
| 16a | `gen_async_run` | equivalent | 1784 | 20.1 | 21.0 |
| 16a | `gen_start_monitor_run` | equivalent | 2239 | 35.3 | 55.0 |
| 16a | `spawn_monitor_exit` | floor | 1201 | 10.0 | 17.0 |
| 16b | `gen_async_run` | equivalent | 2388 | 20.1 | 21.0 |
| 16b | `gen_start_monitor_run` | equivalent | 3212 | 35.3 | 55.0 |
| 16b | `spawn_monitor_exit` | floor | 1479 | 10.0 | 17.0 |
| 16c | `gen_start_stop` | equivalent | 3615 | 73.2 | 83.0 |
| 16d | `gen_async_run_batch` | equivalent | 241380 | 2900 | 2300 |
| 16d | `spawn_monitor_batch` | floor | 211734 | 1965 | 1900 |
| 16e | `gen_start_stop` | equivalent | 3679 | 73.2 | 83.0 |

## Raw (not net): baseline and caller-only share

| Row | Side | Fun | ns | red | words | caller red | caller words |
|---|---|---|--:|--:|--:|--:|--:|
| 0 | bt | baseline: | 1.43 | 1.00 | 0.00 | 1.00 | 0.00 |
| 0 | ex | baseline | 1.40 | 1.00 | 0.00 | 1.00 | 0.00 |
| 0b | bt | loopNoAssign: | 11.7 | 4.01 | 2.00 | 4.01 | 2.00 |
| 0b | ex | baseline | 1.49 | 1.00 | 0.00 | 1.00 | 0.00 |
| 1a | bt | getterSealed:p: | 18.2 | 5.00 | 0.00 | 5.00 | 0.00 |
| 1a | ex | getter_dot | 5.18 | 1.00 | 0.00 | 1.00 | 0.00 |
| 1a | ex | getter_fun | 6.24 | 3.00 | 0.00 | 3.00 | 0.00 |
| 1a | ex | getter_match | 2.93 | 1.00 | 0.00 | 1.00 | 0.00 |
| 1b | bt | getterOpen:p: | 16.1 | 5.00 | 0.00 | 5.00 | 0.00 |
| 1b | ex | getter_dot | 4.92 | 1.00 | 0.00 | 1.00 | 0.00 |
| 1c | bt | sumSealed:p: | 15.1 | 5.00 | 0.00 | 5.00 | 0.00 |
| 1c | ex | point_sum | 6.28 | 3.00 | 0.00 | 3.00 | 0.00 |
| 2a | bt | withX:p: | 33.1 | 6.01 | 6.00 | 6.01 | 6.00 |
| 2a | ex | with_x | 62.9 | 1.00 | 6.00 | 1.00 | 6.00 |
| 2b | bt | construct:a: | 37.5 | 4.03 | 6.00 | 4.03 | 6.00 |
| 2b | ex | construct | 8.59 | 1.04 | 6.00 | 1.04 | 6.00 |
| 2c | bt | constructMap:a: | 386 | 52.2 | 49.0 | 52.2 | 49.0 |
| 2c | ex | construct | 8.21 | 1.05 | 6.00 | 1.05 | 6.00 |
| 2c | ex | construct_map | 109 | 27.0 | 36.0 | 27.0 | 36.0 |
| 2d | bt | constructBag: | 41.5 | 6.00 | 0.00 | 6.00 | 0.00 |
| 2d | ex | mapset_new | 1.51 | 1.00 | 0.00 | 1.00 | 0.00 |
| 2e | bt | constructLeaf:a: | 43.1 | 7.03 | 6.00 | 7.03 | 6.00 |
| 2e | ex | construct | 8.20 | 1.04 | 6.00 | 1.04 | 6.00 |
| 3a | bt | classSealedMethod: | 25.6 | 4.00 | 0.00 | 4.00 | 0.00 |
| 3a | ex | remote_call | 4.53 | 3.00 | 0.00 | 3.00 | 0.00 |
| 3b | bt | sealedClassMethod: | 21.9 | 4.00 | 0.00 | 4.00 | 0.00 |
| 3b | ex | remote_call | 4.17 | 3.00 | 0.00 | 3.00 | 0.00 |
| 3c | bt | openClassMethod: | 19.4 | 4.00 | 0.00 | 4.00 | 0.00 |
| 3c | ex | remote_call | 4.93 | 3.00 | 0.00 | 3.00 | 0.00 |
| 3d | bt | dynClassMethod:c: | 232 | 21.1 | 34.0 | 21.1 | 34.0 |
| 3d | ex | dyn_remote_call | 20.7 | 3.00 | 0.00 | 3.00 | 0.00 |
| 3d | ex | remote_call | 5.42 | 3.00 | 0.00 | 3.00 | 0.00 |
| 3e | bt | inheritedClassMethod: | 21.6 | 4.00 | 0.00 | 4.00 | 0.00 |
| 3e | ex | remote_call | 4.83 | 3.00 | 0.00 | 3.00 | 0.00 |
| 3k | bt | intConstant: | 23.0 | 2.00 | 0.00 | 2.00 | 0.00 |
| 3k | ex | module_attr_int | 1.10 | 1.00 | 0.00 | 1.00 | 0.00 |
| 3k | ex | remote_const_int | 5.31 | 3.00 | 0.00 | 3.00 | 0.00 |
| 3l | bt | stringConstant: | 38.5 | 2.00 | 0.00 | 2.00 | 0.00 |
| 3l | ex | module_attr_string | 1.47 | 1.00 | 0.00 | 1.00 | 0.00 |
| 3l | ex | remote_const_string | 4.98 | 3.00 | 0.00 | 3.00 | 0.00 |
| 3m | bt | symbolConstant: | 25.8 | 2.00 | 0.00 | 2.00 | 0.00 |
| 3m | ex | module_attr_atom | 1.49 | 1.00 | 0.00 | 1.00 | 0.00 |
| 3m | ex | remote_const_atom | 5.01 | 3.00 | 0.00 | 3.00 | 0.00 |
| 4a | bt | dynGetter:o: | 79.0 | 7.02 | 4.00 | 7.02 | 4.00 |
| 4a | ex | getter_dot | 5.54 | 1.00 | 0.00 | 1.00 | 0.00 |
| 4b | bt | dynArea:o: | 64.9 | 7.02 | 4.00 | 7.02 | 4.00 |
| 4b | ex | apply3 | 20.1 | 3.00 | 0.00 | 3.00 | 0.00 |
| 4b | ex | dyn_module | 19.4 | 3.00 | 0.00 | 3.00 | 0.00 |
| 4b | ex | protocol | 21.6 | 8.00 | 0.00 | 8.00 | 0.00 |
| 4c | bt | typedArea:s: | 22.9 | 5.00 | 0.00 | 5.00 | 0.00 |
| 4c | ex | protocol | 21.8 | 8.00 | 0.00 | 8.00 | 0.00 |
| 4c | ex | square_area | 5.24 | 3.00 | 0.00 | 3.00 | 0.00 |
| 5a | bt | inherited:s: | 28.0 | 7.00 | 0.00 | 7.00 | 0.00 |
| 5a | ex | delegate | 7.18 | 4.00 | 0.00 | 4.00 | 0.00 |
| 5b | bt | inheritedViaSelf:s: | 27.9 | 9.00 | 0.00 | 9.00 | 0.00 |
| 5b | ex | delegate_via_self | 7.75 | 5.00 | 0.00 | 5.00 | 0.00 |
| 5c | bt | hasField:s: | 97.8 | 7.02 | 4.00 | 7.02 | 4.00 |
| 5c | ex | has_key | 9.37 | 1.00 | 0.00 | 1.00 | 0.00 |
| 5d | bt | superInstance:s: | 143 | 19.0 | 8.00 | 19.0 | 8.00 |
| 5d | ex | super_override | 7.02 | 4.00 | 0.00 | 4.00 | 0.00 |
| 5e | bt | superClassSide: | 119 | 17.1 | 15.0 | 17.1 | 15.0 |
| 5e | ex | super_module | 5.56 | 4.00 | 0.00 | 4.00 | 0.00 |
| 6a | bt | blockValue:blk: | 9.67 | 3.00 | 0.00 | 3.00 | 0.00 |
| 6a | ex | fun_call | 4.12 | 3.00 | 0.00 | 3.00 | 0.00 |
| 6b | bt | doSum:list: | 677 | 303 | 0.00 | 303 | 0.00 |
| 6b | ex | enum_reduce_sum | 313 | 304 | 0.00 | 304 | 0.00 |
| 6b | ex | lists_foldl | 330 | 303 | 0.00 | 303 | 0.00 |
| 6c | bt | doNoAssign:list: | 867 | 304 | 0.00 | 304 | 0.00 |
| 6c | ex | enum_each | 850 | 304 | 0.00 | 304 | 0.00 |
| 6d | bt | collect:list: | 595 | 404 | 200 | 404 | 200 |
| 6d | ex | enum_map | 1181 | 405 | 200 | 405 | 200 |
| 6e | bt | inject:list: | 741 | 303 | 0.00 | 303 | 0.00 |
| 6e | ex | enum_reduce_sum | 292 | 304 | 0.00 | 304 | 0.00 |
| 6e | ex | lists_foldl | 461 | 303 | 0.00 | 303 | 0.00 |
| 6f | bt | collectWriting:list: | 1026 | 317 | 703 | 317 | 703 |
| 6f | ex | enum_map_counting | 2740 | 414 | 803 | 414 | 803 |
| 6g | bt | selectWriting:list: | 1176 | 315 | 506 | 315 | 506 |
| 6g | ex | enum_filter_counting | 1212 | 316 | 500 | 316 | 500 |
| 6h | bt | dictCollectWriting:d: | 17179 | 2472 | 3334 | 2472 | 3334 |
| 6h | ex | map_collect_counting | 9625 | 1164 | 3714 | 1164 | 3714 |
| 6i | bt | setSum:set: | 853 | 315 | 204 | 315 | 204 |
| 6i | ex | enum_reduce_sum | 2150 | 526 | 509 | 526 | 509 |
| 6j | bt | bagSum:bag: | 2149 | 882 | 608 | 882 | 608 |
| 6j | ex | counts_reduce_sum | 1799 | 665 | 357 | 665 | 357 |
| 7a | bt | actorCall:c: | 1678 | 92.1 | 129 | 36.1 | 62.0 |
| 7a | ex | gen_call | 1132 | 38.1 | 56.0 | 17.1 | 33.0 |
| 7b | bt | actorUpdate:c: | 1926 | 95.1 | 141 | 36.1 | 62.0 |
| 7b | ex | gen_update | 1481 | 38.1 | 56.0 | 17.1 | 33.0 |
| 7c | bt | actorCast:c: | 781 | 68.5 | 64.0 | 24.1 | 17.0 |
| 7c | ex | gen_cast | 278 | 19.6 | 12.0 | 7.02 | 3.00 |
| 7d | bt | actorProbe:c: | 2394 | 98.1 | 132 | 36.1 | 62.0 |
| 7d | ex | gen_probe | 1078 | 38.1 | 56.0 | 17.1 | 33.0 |
| 7e | bt | actorViaSelfSub:c: | 2626 | 150 | 192 | 36.1 | 62.0 |
| 7e | ex | gen_via_self | 1175 | 43.1 | 56.0 | 17.0 | 33.0 |
| 7f | bt | actorViaSelf:c: | 1999 | 119 | 168 | 36.1 | 62.0 |
| 7f | ex | gen_via_self | 1149 | 42.1 | 56.0 | 17.0 | 33.0 |
| 7g | bt | actorSumOf:c: | 1759 | 100 | 139 | 36.2 | 64.0 |
| 7g | ex | gen_sum_of | 1074 | 38.0 | 56.0 | 17.0 | 33.0 |
| 8a | bt | onDoNoRaise: | 37.0 | 9.02 | 3.00 | 9.02 | 3.00 |
| 8a | ex | try_no_raise | 4.67 | 1.00 | 0.00 | 1.00 | 0.00 |
| 8b | bt | onDoRaise: | 554 | 40.8 | 151 | 40.8 | 151 |
| 8b | ex | try_raise | 90.1 | 14.1 | 36.0 | 14.1 | 36.0 |
| 9a | bt | resultOk: | 69.3 | 15.1 | 12.0 | 15.1 | 12.0 |
| 9a | ex | ok_match | 9.07 | 3.02 | 3.00 | 3.02 | 3.00 |
| 9b | bt | resultIsOk:r: | 12.2 | 4.00 | 0.00 | 4.00 | 0.00 |
| 9b | ex | ok_is_ok | 2.16 | 1.00 | 0.00 | 1.00 | 0.00 |
| 10a | bt | dictPut:d: | 38.5 | 5.03 | 10.0 | 5.03 | 10.0 |
| 10a | ex | map_put | 18.8 | 2.01 | 6.00 | 2.01 | 6.00 |
| 10b | bt | dictAt:d: | 23.4 | 4.00 | 0.00 | 4.00 | 0.00 |
| 10b | ex | map_get | 6.78 | 4.00 | 0.00 | 4.00 | 0.00 |
| 10c | bt | listAdd:list: | 294 | 8.65 | 202 | 8.65 | 202 |
| 10c | ex | list_append | 278 | 5.52 | 200 | 5.52 | 200 |
| 10d | bt | listIncludes:list: | 103 | 10.0 | 0.00 | 10.0 | 0.00 |
| 10d | ex | list_member | 98.6 | 9.00 | 0.00 | 9.00 | 0.00 |
| 10e | bt | stringConcat:s: | 148 | 5.07 | 11.0 | 5.07 | 11.0 |
| 10e | ex | binary_concat | 109 | 1.05 | 8.00 | 1.05 | 8.00 |
| 11a | bt | sumToDo: | 232 | 103 | 7.00 | 103 | 7.00 |
| 11a | ex | sum_recursive | 174 | 103 | 0.00 | 103 | 0.00 |
| 11a | ex | sum_reduce_range | 747 | 253 | 0.00 | 253 | 0.00 |
| 11b | bt | add:a: | 1.88 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11b | ex | add | 1.96 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11c | bt | addUntyped:a: | 8.75 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11c | ex | add | 2.40 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11d | bt | ifTrueIfFalse:a: | 8.19 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11d | ex | if_else | 2.22 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11e | bt | lessTyped:a: | 8.41 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11e | ex | less | 2.13 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11f | bt | whileTyped:a: | 68.3 | 20.0 | 7.00 | 20.0 | 7.00 |
| 11f | ex | while_to | 12.1 | 8.00 | 0.00 | 8.00 | 0.00 |
| 11g | bt | maxTyped:a: | 16.2 | 5.00 | 0.00 | 5.00 | 0.00 |
| 11g | ex | max_of | 1.55 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11h | bt | litLess:b: | 8.66 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11h | ex | lit_less | 1.51 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11i | bt | untypedLess:a:b: | 8.62 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11i | ex | less_ab | 1.87 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11j | bt | typedLess:a:b: | 8.28 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11j | ex | less_ab | 2.47 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11k | bt | litAdd:b: | 10.2 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11k | ex | lit_add | 1.53 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11l | bt | actorSpin:c: | 2157 | 100 | 201 | 36.1 | 62.0 |
| 11l | ex | gen_spin | 1262 | 46.1 | 80.0 | 17.0 | 33.0 |
| 11m | bt | litStrLess:b: | 21.6 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11m | ex | lit_str_less | 17.5 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11n | bt | untypedStrLess:a:b: | 47.6 | 11.0 | 2.00 | 11.0 | 2.00 |
| 11n | ex | less_ab | 3.47 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11o | bt | litSymLess:b: | 43.3 | 8.01 | 2.00 | 8.01 | 2.00 |
| 11o | ex | lit_sym_less | 6.04 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11p | bt | typedStrLess:a:b: | 9.04 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11p | ex | less_ab | 4.02 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11q | bt | sumIntervalDo: | 262 | 104 | 7.00 | 104 | 7.00 |
| 11q | ex | sum_recursive | 174 | 103 | 0.00 | 103 | 0.00 |
| 11q | ex | sum_reduce_range | 655 | 253 | 0.00 | 253 | 0.00 |
| 11r | bt | sumWhile: | 997 | 305 | 8.00 | 305 | 8.00 |
| 11r | ex | sum_recursive | 174 | 103 | 0.00 | 103 | 0.00 |
| 11r | ex | sum_reduce_range | 685 | 253 | 0.00 | 253 | 0.00 |
| 11s | bt | intervalDoNoAssign: | 2058 | 590 | 99.0 | 590 | 99.0 |
| 11s | ex | each_range | 761 | 455 | 3.00 | 455 | 3.00 |
| 12a | bt | classOf:p: | 40.5 | 7.02 | 3.00 | 7.02 | 3.00 |
| 12a | ex | struct_of | 5.16 | 1.00 | 0.00 | 1.00 | 0.00 |
| 12b | bt | isKindOf:p: | 51.2 | 10.0 | 6.00 | 10.0 | 6.00 |
| 12b | ex | is_struct_check | 4.66 | 1.00 | 0.00 | 1.00 | 0.00 |
| 12c | bt | isKindOfBuiltin:s: | 29.1 | 7.01 | 3.00 | 7.01 | 3.00 |
| 12c | ex | is_binary_check | 4.22 | 1.00 | 0.00 | 1.00 | 0.00 |
| 13a | bt | ffiInt:a: | 19.3 | 2.00 | 0.00 | 2.00 | 0.00 |
| 13a | ex | apply_phash2 | 13.5 | 2.00 | 0.00 | 2.00 | 0.00 |
| 13a | ex | direct_phash2 | 12.3 | 2.00 | 0.00 | 2.00 | 0.00 |
| 13b | bt | ffiBinary:a: | 24.2 | 2.00 | 3.00 | 2.00 | 3.00 |
| 13b | ex | apply_integer_to_binary | 22.9 | 2.00 | 3.00 | 2.00 | 3.00 |
| 13b | ex | direct_integer_to_binary | 18.0 | 2.00 | 3.00 | 2.00 | 3.00 |
| 13c | bt | ffiOkTuple:d: | 32.2 | 5.07 | 10.0 | 5.07 | 10.0 |
| 13c | ex | apply_maps_find | 11.9 | 2.00 | 3.00 | 2.00 | 3.00 |
| 13c | ex | direct_maps_find | 13.8 | 2.00 | 3.00 | 2.00 | 3.00 |
| 13d | bt | ffiOk: | 21.2 | 6.04 | 7.00 | 6.04 | 7.00 |
| 13d | ex | apply_ffi_ok | 4.93 | 3.00 | 0.00 | 3.00 | 0.00 |
| 13e | bt | ffiBinaryArg:s: | 32.4 | 2.00 | 0.00 | 2.00 | 0.00 |
| 13e | ex | apply_phash2 | 29.1 | 2.00 | 0.00 | 2.00 | 0.00 |
| 13e | ex | direct_phash2 | 26.4 | 2.00 | 0.00 | 2.00 | 0.00 |
| 14a | bt | tupleAt:t: | 11.7 | 4.00 | 0.00 | 4.00 | 0.00 |
| 14a | ex | tuple_elem | 2.95 | 1.00 | 0.00 | 1.00 | 0.00 |
| 14b | bt | classReference: | 1.70 | 1.00 | 0.00 | 1.00 | 0.00 |
| 14b | ex | module_ref | 1.40 | 1.00 | 0.00 | 1.00 | 0.00 |
| 15a | bt | poolStartTerminate:pool: | 16467 | 368 | 464 | 197 | 248 |
| 15a | ex | pool_start_terminate | 6279 | 277 | 317 | 75.2 | 58.0 |
| 15b | bt | cappedPoolStartTerminate:pool: | 18644 | 436 | 597 | 223 | 310 |
| 15b | ex | pool_start_terminate | 8563 | 278 | 317 | 75.2 | 58.0 |
| 16a | bt | asyncStartRun: | 9883 | 43.2 | 42.0 | 43.2 | 42.0 |
| 16a | ex | gen_async_run | 1785 | 21.1 | 21.0 | 21.1 | 21.0 |
| 16a | ex | gen_start_monitor_run | 2240 | 36.3 | 55.0 | 36.3 | 55.0 |
| 16a | ex | spawn_monitor_exit | 1202 | 11.0 | 17.0 | 11.0 | 17.0 |
| 16b | bt | asyncStartRunWith: | 9608 | 43.2 | 42.0 | 43.2 | 42.0 |
| 16b | ex | gen_async_run | 2389 | 21.1 | 21.0 | 21.1 | 21.0 |
| 16b | ex | gen_start_monitor_run | 3214 | 36.3 | 55.0 | 36.3 | 55.0 |
| 16b | ex | spawn_monitor_exit | 1481 | 11.0 | 17.0 | 11.0 | 17.0 |
| 16c | bt | spawnStop: | 11122 | 116 | 147 | 116 | 147 |
| 16c | ex | gen_start_stop | 3617 | 74.2 | 83.0 | 74.2 | 83.0 |
| 16d | bt | asyncStartBatch: | 577714 | 4350 | 4486 | 4309 | 4486 |
| 16d | ex | gen_async_run_batch | 241382 | 2901 | 2300 | 2901 | 2300 |
| 16d | ex | spawn_monitor_batch | 211735 | 1966 | 1900 | 1966 | 1900 |
| 16e | bt | dynamicSpawnStop: | 13088 | 235 | 208 | 235 | 208 |
| 16e | ex | gen_start_stop | 3680 | 74.2 | 83.0 | 74.2 | 83.0 |
