# Untraced time: ns/op from a separate pass with nothing traced

Until this change the harness took ns/op from the same pass it counted
reductions and heap words in, under a GC trace of every process. The trace
slows what it watches, unevenly: every process started under it inherits the
trace and every GC sends a message to the tracer. Each measurement now runs
the operation N times untraced (the time) and N times under the trace (the
counts).

## Conditions

| | |
|---|---|
| Commit | `main` at `ff4e28688` plus this change and `results/bench-equivalents.md`'s |
| Compiler | installed `dist/` build, `beamtalk build --optimize` |
| Machine | Apple M5 Max, 18 schedulers, OTP 28 (erts 16.4), Elixir 1.20.1, shared with other work |
| Rounds | 7, both runs |
| Before | the same machine and commit an hour earlier, before both changes (so 16a, 16b, 16d compare with the `spawn_monitor` floor there) |

## What moved (ns per op, net; ratio BT/EX)

| Row | Traced BT | Traced EX | Traced x | Untraced BT | Untraced EX | Untraced x |
|---|--:|--:|--:|--:|--:|--:|
| 16a | 7743 | 690 (floor) | 11.2 | 2744 | 783 | 3.5 |
| 16b | 7610 | 687 (floor) | 11.1 | 2751 | 784 | 3.5 |
| 16c | 8378 | 2091 | 4.0 | 3417 | 1683 | 2.0 |
| 16d | 629658 | 55843 (floor) | 11.3 | 266404 | 68519 | 3.9 |
| 7a | 921 | 827 | 1.1 | 745 | 582 | 1.3 |
| 7c | 411 | 126 | 3.3 | 268 | 113 | 2.4 |
| 3e | 200 | 3.29 | 60.8 | 88.7 | 12.8 | 6.9 |
| 11f | 47.7 | 3.08 | 15.5 | 10.4 | 3.31 | 3.2 |
| 13c | 58.2 | 6.65 | 8.7 | 10.6 | 7.21 | 1.5 |
| 13d | 40.6 | 1.87 | 21.7 | 5.93 | 5.28 | 1.1 |
| 2b | 49.7 | 30.0 | 1.7 | 21.1 | 1.91 | 11.1 |
| 2e | 239 | 30.4 | 7.8 | 78.2 | 1.78 | 43.9 |

- **Process-start rows** lose most of their gap: the trace slowed Beamtalk's
  actor start 2.5-3x and the Elixir equivalent much less.
- **Allocating rows can move the other way.** Under the trace, `%Point{}`
  (2b, 2e) cost 30 ns on the Elixir side; untraced it costs 2 ns, so the
  constructor rows' ratios rise (2b 1.7x to 11x). The trace's per-GC cost
  had been hiding a real gap there.
- **Reductions and words are unchanged** (identical to the first decimal
  in every row but a few actor rows, which differ by under 1%): the counting
  pass sees the same work.
- Time on this machine stays noisy (it was shared): read single-row moves of
  under about 2x with care, as before.

## Full run

### Results (median of rounds, net of each side's loop baseline)

| Row | Operation | BT ns | BT red | BT words | EX ns | EX red | EX words | ns x | red x | words x | +red | +words | Elixir side | Beamtalk compiles to |
|---|---|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|---|---|
| 0 | loop overhead (subtracted) | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | `baseline` (floor) | letrec loop, last threaded as a loop argument |
| 0b | timesRepeat: whose block assigns nothing | 1.11 | 3.01 | 2.00 | -0.03 | 0.00 | 0.00 | - | - | - | 3.01 | 2.00 | `baseline` (floor) | send(N, 'timesRepeat:', [fun]); Integer>>timesRepeat: dispatches ifTrue:ifFalse: per step |
| 1a | getter on a sealed Value: p x / p.x | 2.85 | 3.00 | 0.00 | 1.33 | 0.00 | 0.00 | 2.1 | - | - | 3.00 | 0.00 | `getter_dot` (equivalent) | tag-guarded direct VbPoint:dispatch/3 (BT-4069); mismatch falls back to send/3 |
| 1b | getter on an open Value: p x / p.x | 3.25 | 3.00 | 0.00 | 1.35 | 0.00 | 0.00 | 2.4 | - | - | 3.00 | 0.00 | `getter_dot` (equivalent) | send(P, x, []) -> classify, tagged-map class lookup (ETS + cache), Mod:dispatch/3 (open receiver stays dynamic) |
| 1c | method on a sealed Value: p sum / Point.sum(p) | 4.28 | 3.00 | 0.00 | 1.31 | 2.00 | 0.00 | 3.3 | 1.5 | - | 1.00 | 0.00 | `point_sum` (equivalent) | send(P, sum, []), same path as 1a |
| 2a | functional update: p withX: 3 / %{p \| x: 3} | 6.93 | 4.01 | 6.00 | 31.4 | 0.00 | 6.00 | 0.2 | - | 1.0 | 4.01 | 0.00 | `with_x` (equivalent) | send(P, 'withX:', [3]), same path as 1a + maps:put |
| 2b | construct: VbPoint x: a y: 4 / %Point{x: a, y: 4} | 21.1 | 3.03 | 6.00 | 1.91 | 0.03 | 6.00 | 11.1 | - | 1.0 | 3.00 | 0.00 | `construct` (equivalent) | whereis_class + class_send: gen_server:call into the VbPoint class process |
| 2c | construct via new: VbPoint new: #{#x => a, #y => 4} / struct!(Point, %{x: a, y: 4}) | 143 | 53.1 | 49.0 | 37.2 | 26.0 | 36.0 | 3.8 | 2.0 | 1.4 | 27.1 | 13.0 | `construct_map` (equivalent) | class_send('new:') -> direct constructor: VbPoint:new/1 in the caller -> check_init_args/5, declared fields from one {declared_fields, C} derived-cache hit (BT-4281) |
| 2d | construct an indirect stdlib Value: Bag new / MapSet.new() | 24.7 | 6.00 | 0.00 | 3.09 | 0.00 | 0.00 | 8.0 | - | - | 6.00 | 0.00 | `mapset_new` (equivalent) | guarded static `new` (BT-4409): one persistent_term:get of the class's static call key, its {bt@stdlib@bag, new, Tag} target matched in the map (BT-4442), then bt@stdlib@bag:new() in the caller (BT-4132 anchors indirect Values) |
| 2e | keyword construct, indirect user Value: VbLeaf w: a / %Point{x: a, y: 4} | 78.2 | 15.1 | 29.0 | 1.78 | 0.03 | 6.00 | 43.9 | - | 4.8 | 15.1 | 23.0 | `construct` (equivalent) | guarded direct keyword constructor: one persistent_term:get of the static call key, then VbLeaf:'w:'(ClassRef, A) (BT-4132) |
| 3a | `class sealed` method, sealed class / Mod.fun(arg) | 8.37 | 3.00 | 0.00 | 0.91 | 2.00 | 0.00 | 9.2 | 1.5 | - | 1.00 | 0.00 | `remote_call` (equivalent) | guarded direct call: one persistent_term:get of the class's static call key (an atom), its {Mod, Fun, Tag} target matched in the map to ClassRef (BT-4316, BT-4442), then Mod:'class_double:'(ClassRef, 21) |
| 3b | class method, sealed class / Mod.fun(arg) | 25.5 | 3.00 | 0.00 | 13.3 | 2.00 | 0.00 | 1.9 | 1.5 | - | 1.00 | 0.00 | `remote_call` (equivalent) | guarded direct call, as 3a: `class sealed` plays no part (ADR 0142, BT-4301) |
| 3c | class method, open class / Mod.fun(arg) | 33.3 | 3.00 | 0.00 | 13.3 | 2.00 | 0.00 | 2.5 | 1.5 | - | 1.00 | 0.00 | `remote_call` (equivalent) | guarded direct call, as 3a: open class (ADR 0142, BT-4301) |
| 3d | class method, class in a variable / mod.fun(arg) | 84.0 | 28.0 | 37.0 | 16.7 | 2.00 | 0.00 | 5.0 | 14.0 | - | 26.0 | 37.0 | `dyn_remote_call` (equivalent) | send(C, 'double:', [21]) -> class_send: runs in the caller (ADR 0142, BT-4300) |
| 3e | inherited class method, open stateless subclass / Mod.fun(arg) | 88.7 | 26.1 | 34.0 | 12.8 | 2.00 | 0.00 | 6.9 | 13.0 | - | 24.1 | 34.0 | `remote_call` (equivalent) | whereis_class + class_send: inherited method resolved by the owner memo, runs in the caller (BT-4300) |
| 3k | integer class-side constant: Errs protocolError / Mod.const() | 8.10 | 1.00 | 0.00 | 1.13 | 2.00 | 0.00 | 7.2 | 0.5 | - | -1.00 | 0.00 | `remote_const_int` (equivalent) | folded constant: one persistent_term:get of the class's static call key, its {constant_value, 1, Mod, Fun, Tag} key matched in the map, then the literal 1 in place (BT-4363) |
| 3l | string class-side constant: Errs name / Mod.const() | 21.2 | 1.00 | 0.00 | 1.04 | 2.00 | 0.00 | 20.5 | 0.5 | - | -1.00 | 0.00 | `remote_const_string` (equivalent) | folded constant, as 3k: the key and the hit arm carry the tagged {'beamtalk_string', <<...>>} term (BT-4504) |
| 3m | symbol class-side constant: Errs tag / Mod.const() | 11.3 | 1.00 | 0.00 | 1.13 | 2.00 | 0.00 | 10.0 | 0.5 | - | -1.00 | 0.00 | `remote_const_atom` (equivalent) | folded constant, as 3k: the key and the hit arm carry the atom (BT-4504) |
| 4a | untyped receiver: o x / o.x | 35.6 | 9.02 | 4.00 | 1.34 | 0.00 | 0.00 | 26.5 | - | - | 9.02 | 4.00 | `getter_dot` (equivalent) | send(O, x, []) -> classify, tagged-map class lookup (per-process memo, BT-4623), Mod:dispatch/3 (untyped receiver stays dynamic) |
| 4b | untyped receiver: o area / protocol | 35.8 | 9.02 | 4.00 | 7.98 | 7.00 | 0.00 | 4.5 | 1.3 | - | 2.02 | 4.00 | `protocol` (equivalent) | send(O, area, []), same path as 4a |
| 4c | typed open Value: s area / Square.area(s) | 2.78 | 3.00 | 0.00 | 1.29 | 2.00 | 0.00 | 2.2 | 1.5 | - | 1.00 | 0.00 | `square_area` (equivalent) | send(S, area, []), same path as 4a (open class stays dynamic) |
| 5a | inherited method: s base / defdelegate | 3.33 | 4.00 | 0.00 | 1.49 | 3.00 | 0.00 | 2.2 | 1.3 | - | 1.00 | 0.00 | `delegate` (equivalent) | send(S, base, []): VbSub:dispatch/3 misses, extensions lookup, VbBase:dispatch/3 |
| 5b | self-send to inherited: s viaSelf / local call | 5.12 | 6.00 | 0.00 | 1.76 | 4.00 | 0.00 | 2.9 | 1.5 | - | 2.00 | 0.00 | `delegate_via_self` (equivalent) | send(S, viaSelf, []), then `self base` is a second full send |
| 5c | runtime-resolved method: s hasField: #v / Map.has_key? | 61.6 | 9.02 | 4.00 | 9.24 | 0.00 | 0.00 | 6.7 | - | - | 9.02 | 4.00 | `has_key` (equivalent) | send(S, 'hasField:', [v]) -> beamtalk_reflection:has_field/2 |
| 6a | block value: x / fun.(x) | 1.09 | 2.00 | 0.00 | 0.85 | 2.00 | 0.00 | 1.3 | 1.0 | - | 0.00 | 0.00 | `fun_call` (equivalent) | is_function(Blk, 1) guard, then apply Blk(41) |
| 6b | do: summing 100 elements / Enum.reduce | 210 | 302 | 0.00 | 295 | 303 | 0.00 | 0.7 | 1.0 | - | -1.00 | 0.00 | `enum_reduce_sum` (equivalent) | lists:foldl over a fun whose accumulator is the bare `sum` (BT-4116); + with coercion try |
| 6c | do: over 100, no assignment / Enum.each | 325 | 303 | 0.00 | 292 | 303 | 0.00 | 1.1 | 1.0 | - | 0.00 | 0.00 | `enum_each` (equivalent) | is_list guard, lists:foreach(fun) |
| 6d | collect: 100 elements / Enum.map | 650 | 403 | 200 | 793 | 404 | 200 | 0.8 | 1.0 | 1.0 | -0.84 | 0.00 | `enum_map` (equivalent) | is_list guard, lists:map(fun); * with is_number guard |
| 6e | inject:into: 100 elements / Enum.reduce | 200 | 302 | 0.00 | 290 | 303 | 0.00 | 0.7 | 1.0 | - | -1.00 | 0.00 | `enum_reduce_sum` (equivalent) | is_list guard, lists:foldl(fun); + with coercion try |
| 6f | collect: writing an outer local, 100 elements / Enum.map_reduce | 557 | 316 | 703 | 1149 | 413 | 803 | 0.5 | 0.8 | 0.9 | -97.0 | -100.0 | `enum_map_counting` (equivalent) | is_list guard, lists:foldl(fun) carrying {AccList, Count}; the fold result is reversed |
| 6g | select: writing an outer local, 100 elements / Enum.reduce | 544 | 315 | 503 | 539 | 315 | 500 | 1.0 | 1.0 | 1.0 | -0.04 | 3.00 | `enum_filter_counting` (equivalent) | as 6f, the item or nothing added per call |
| 6h | Dictionary collect: writing an outer local, 100 entries / Enum.reduce | 7635 | 2399 | 3513 | 4520 | 1166 | 3714 | 1.7 | 2.1 | 0.9 | 1233 | -201 | `map_collect_counting` (equivalent) | is_list guard, keyed_foldl/5: maps:to_list pairs, the same fold fun, one {K, Item} recorded per call; maps:from_list |
| 7a | actor sync read: c count / GenServer.call | 745 | 88.0 | 133 | 582 | 37.2 | 56.0 | 1.3 | 2.4 | 2.4 | 50.9 | 77.0 | `gen_call` (equivalent) | send(C, count, []) -> beamtalk_actor:sync_send, gen_server:call + telemetry/trace/ctx hooks both sides |
| 7b | actor state update: c increment / GenServer.call | 782 | 91.0 | 147 | 576 | 37.2 | 56.0 | 1.4 | 2.4 | 2.6 | 53.9 | 91.0 | `gen_update` (equivalent) | as 7a |
| 7c | actor cast: c increment! / GenServer.cast | 268 | 66.6 | 72.0 | 113 | 18.5 | 12.0 | 2.4 | 3.6 | 6.0 | 48.1 | 60.0 | `gen_cast` (equivalent) | beamtalk_message_dispatch:cast -> gen_server:cast + the same hooks |
| 7d | actor method doing self hasField: / GenServer.call | 755 | 94.0 | 136 | 585 | 37.2 | 56.0 | 1.3 | 2.5 | 2.4 | 56.9 | 80.0 | `gen_probe` (equivalent) | as 7a; in the actor `self hasField:` misses the module and walks the runtime method resolver |
| 7e | inherited actor method doing self increment / delegated GenServer.call | 960 | 147 | 202 | 585 | 42.2 | 56.0 | 1.6 | 3.5 | 3.6 | 105 | 146 | `gen_via_self` (equivalent) | as 7a; the subclass's dispatch/4 default arm takes the memoised inherited_target/2 verdict to the owner (BT-4280) |
| 7f | actor method doing self increment / GenServer.call | 846 | 113 | 178 | 582 | 41.2 | 56.0 | 1.5 | 2.8 | 3.2 | 72.2 | 122 | `gen_via_self` (equivalent) | as 7a; the self-send is a static call inside the class module |
| 7g | actor method reading two getters of a typed sealed Value / GenServer.call | 774 | 94.0 | 143 | 577 | 37.2 | 56.0 | 1.3 | 2.5 | 2.6 | 56.9 | 87.0 | `gen_sum_of` (equivalent) | as 7a; each `p x` is a tag + __is_slot/1-guarded maps:get with no cell bracket, the `+` a guarded BIF with none either (BT-4279) |
| 8a | on: Error do: without a raise / try-rescue | 11.6 | 3.00 | 0.00 | 3.26 | 0.00 | 0.00 | 3.6 | - | - | 3.00 | 0.00 | `try_no_raise` (equivalent) | `Error` class ref built per entry (whereis_class + module_name gen_server:call), class_vars snapshot, try |
| 8b | on: Error do: with a raise / raise-rescue | 271 | 90.2 | 167 | 89.2 | 13.1 | 36.0 | 3.0 | 6.9 | 4.6 | 77.1 | 131 | `try_raise` (equivalent) | as 8a + `Error signal:` raised in the caller behind its caller-safe raise key (one persistent_term read, BT-4270), wrapped and class-matched; frames built only on read |
| 9a | (Result ok: x) value / {:ok, x} match | 27.3 | 14.1 | 12.0 | 4.32 | 2.01 | 3.00 | 6.3 | 7.0 | 4.0 | 12.0 | 9.00 | `ok_match` (equivalent) | class_send(Result, 'ok:') gen_server:call; `value` as a block-or-send case |
| 9b | r isOk / match?({:ok, _}, r) | 4.06 | 3.00 | 0.00 | 0.15 | 0.00 | 0.00 | - | - | - | 3.00 | 0.00 | `ok_is_ok` (equivalent) | tag-guarded direct Result:dispatch/3 (BT-4069); mismatch falls back to send/3 |
| 10a | Dictionary at:put: / Map.put | 9.76 | 4.01 | 10.0 | 5.46 | 1.01 | 6.00 | 1.8 | 4.0 | 1.7 | 3.00 | 4.00 | `map_put` (equivalent) | send(D, 'at:put:', ...) -> Dictionary:dispatch/3 -> maps:put |
| 10b | Dictionary at: / Map.get | 5.11 | 3.00 | 0.00 | 1.57 | 3.00 | 0.00 | 3.3 | 1.0 | - | 0.00 | 0.00 | `map_get` (equivalent) | send(D, 'at:', ...) -> Dictionary:dispatch/3 -> maps:get |
| 10c | List add: (100 elements) / l ++ [x] | 159 | 7.70 | 202 | 161 | 4.69 | 200 | 1.0 | 1.6 | 1.0 | 3.01 | 2.00 | `list_append` (equivalent) | send(L, 'add:', [7]) -> List primitive (++) |
| 10d | List includes: (100 elements) / Enum.member? | 53.1 | 9.00 | 0.00 | 54.0 | 8.00 | 0.00 | 1.0 | 1.1 | - | 1.00 | 0.00 | `list_member` (equivalent) | send(L, 'includes:', [50]) -> List primitive (lists:member) |
| 10e | String ++ / <> | 24.0 | 9.05 | 11.0 | 44.4 | 0.04 | 8.00 | 0.5 | - | 1.4 | 9.01 | 3.00 | `binary_concat` (equivalent) | is_list guard, iolist_to_binary([binary_to_list(S), binary_to_list("!")]) |
| 11a | 1 to: 100 do: summing / recursive sum | 90.3 | 102 | 7.00 | 55.4 | 102 | 0.00 | 1.6 | 1.0 | - | 0.03 | 7.00 | `sum_recursive` (equivalent) | letrec loop; + with is_number guard and coercion try |
| 11b | a + 1, a :: Integer / a + 1 | -0.01 | 0.00 | 0.00 | 0.05 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | `add` (equivalent) | erlang:'+'(A, 1) |
| 11c | a + 1, a untyped / a + 1 | 1.30 | 0.00 | 0.00 | 0.28 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | `add` (equivalent) | is_number guard, erlang:'+' |
| 11d | a > 0 ifTrue: [1] ifFalse: [2] / if | 1.35 | 0.00 | 0.00 | 0.30 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | `if_else` (equivalent) | send(Bool, 'ifTrue:ifFalse:', [fun, fun]) -> True:dispatch/3 |
| 11e | a < 10, a :: Integer / a < 10 | 1.28 | 0.00 | 0.00 | 0.23 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | `less` (equivalent) | is_number guard (declared Integer, BT-4823), erlang:'<' |
| 11f | [a > i] whileTrue:, a :: Integer / recursion | 10.4 | 19.0 | 7.00 | 3.31 | 7.00 | 0.00 | 3.2 | 2.7 | - | 12.0 | 7.00 | `while_to` (equivalent) | letrec loop; is_number guard on the typed limit (BT-4823), its number arm an is_number(I) test (ADR 0116 addendum, BT-5210), erlang:'>'; else send_number_comparison/4 |
| 11g | a max: 3, a :: Integer / max(a, 3) | 3.05 | 4.00 | 0.00 | 0.16 | 0.00 | 0.00 | - | - | - | 4.00 | 0.00 | `max_of` (equivalent) | Number>>max: (self guarded: Number is not a proven class; the declared other is tested, BT-5210), erlang:'>' |
| 11h | 5 < b, b untyped / 5 < b | 1.20 | 0.00 | 0.00 | 0.02 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | `lit_less` (equivalent) | case is_number(B): erlang:'<'(5, B); else send_number_comparison(B, 'lessThanFromNumber:', [5], '<') (ADR 0116 addendum, BT-5210; the call arm gives the site a frame) |
| 11i | a < b, both untyped / a < b | 1.38 | 0.00 | 0.00 | 0.21 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | `less_ab` (equivalent) | is_number(A) -> is_number(B) ? erlang:'<'(A, B) : send_number_comparison/4; else send(A, '<', [B]) (BT-5210; no is_binary arm since BT-5261) |
| 11j | a < b, a :: Integer, b untyped / a < b | 1.30 | 0.00 | 0.00 | 0.22 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | `less_ab` (equivalent) | as 11e, with B untyped: is_number guard on the declared-Integer A, its true arm is_number(B) ? erlang:'<'(A, B) : send_number_comparison/4 (BT-5210) |
| 11k | 5 + b, b untyped / 5 + b | 1.31 | 0.00 | 0.00 | 0.24 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | `lit_add` (equivalent) | erlang:'+'(5, B) in a try; on badarith an is_number(B) test then send_number_coercion/4 (the arithmetic reference the comparison addendum matches) |
| 11m | "m" < b, b untyped / "m" < b | 8.72 | 0.00 | 0.00 | 6.29 | 0.00 | 0.00 | 1.4 | - | - | 0.00 | 0.00 | `lit_str_less` (equivalent) | case is_record(B, beamtalk_string, 2): erlang:'<'("m", B); else erlang:error({beamtalk_ordering_type_error, "m", '<', B}) (BT-5213; frame-free) |
| 11n | a < b, both untyped Strings / a < b | 11.1 | 10.0 | 2.00 | 0.38 | 0.00 | 0.00 | - | - | - | 10.0 | 2.00 | `less_ab` (equivalent) | is_number(A) false for a tagged String: send(A, '<', [B]) -> String>>< body: is_record(B, beamtalk_string, 2) ? erlang:'<' : erlang:error({beamtalk_ordering_type_error, ...}) (BT-5213) |
| 11p | a < b, a :: String, b :: String / a < b | 1.27 | 0.00 | 0.00 | 0.36 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | `less_ab` (equivalent) | is_record(A, beamtalk_string, 2) -> is_record(B, beamtalk_string, 2) ? erlang:'<'(A, B) : erlang:error({beamtalk_ordering_type_error, ...}); else send(A, '<', [B]) (BT-5261; inline, was a dispatch to String>><) |
| 11o | #m < b, b untyped / :m < b | 10.2 | 7.01 | 2.00 | 1.73 | 0.00 | 0.00 | 5.9 | - | - | 7.01 | 2.00 | `lit_sym_less` (equivalent) | send(A, '<', [B]) -> Symbol>>< body: is_atom(B) and not nil/true/false ? erlang:'<' : erlang:error({beamtalk_ordering_type_error, ...}) (BT-5213) |
| 11l | actor method [0 < self.n] whileTrue: writing a field / GenServer.call | 870 | 96.2 | 217 | 609 | 45.2 | 80.0 | 1.4 | 2.1 | 2.7 | 51.0 | 137 | `gen_spin` (equivalent) | as 7a; in the actor (cell mode, ADR 0156) the loop is a plain letrec whose condition and body are plain expressions in the loop function (`let _CondVal = <cond> in case _CondVal of ...`, `let _ = <body> in apply Loop ()`, BT-6136; no per-iteration fun), lowered in place, so each self.count access uses the inline cell form (erlang:get/put on '$bt_actor_state', maps:get/put on the cell's map) with no take() capture and no beamtalk_actor_state get/put per iteration (BT-6094); the condition 0 < self.count keeps the BT-4279 fast path is_number(Count) -> erlang:'<', else send_number_comparison/4 |
| 12a | p class / p.__struct__ | 8.47 | 1.02 | 4.00 | 1.55 | 0.00 | 0.00 | 5.5 | - | - | 1.02 | 4.00 | `struct_of` (equivalent) | typed receiver (BT-4127): is_map + tag guard, erlang:whereis + class-object tuple with the pinned module; untyped: beamtalk_primitive:class_of_object derived-cache hit |
| 12b | p isKindOf: VbPoint / is_struct(p, Point) | 85.8 | 15.1 | 15.0 | 8.03 | 0.00 | 0.00 | 10.7 | - | - | 15.1 | 15.0 | `is_struct_check` (equivalent) | class ref built per call (whereis_class + module_name_safe) + send(P, 'isKindOf:') -> direct objectIsKindOf/2 call (no FFI proxy, BT-4410): one memoised {is_kind_of, C, B} lookup (BT-4221) |
| 12c | s isKindOf: String / is_binary(s) | 15.8 | 2.00 | 0.00 | 0.95 | 0.00 | 0.00 | 16.7 | - | - | 2.00 | 0.00 | `is_binary_check` (equivalent) | as 12b, but the String literal bakes its module (whereis only, no module_name_safe, BT-4411) and String:dispatch/3 takes the memoised inherited_target verdict {value, Object, ...} straight to Object:dispatch/3 (BT-4260; no per-level extensions walk) |
| 13a | FFI call, integer result / direct call | 8.33 | 1.00 | 0.00 | 7.87 | 1.00 | 0.00 | 1.1 | 1.0 | - | 0.00 | 0.00 | `direct_phash2` (equivalent) | direct erlang:phash2(A) in a try (BT-4485), behind an is_number/is_atom/is_pid argument guard: the spec proves the Integer result needs no coercion; errors go to ffi_call_raised/8 |
| 13b | FFI call, binary result, caller-typed / direct call | 10.6 | 1.00 | 3.00 | 10.1 | 1.01 | 3.00 | 1.0 | 1.0 | 1.0 | -0.01 | 0.00 | `direct_integer_to_binary` (equivalent) | direct erlang:integer_to_binary(A) in a try (BT-4755), behind an is_number/is_atom/is_pid argument guard: the spec's binary() result (String \| Binary) needs no coercion; errors go to ffi_call_raised/8 |
| 13e | FFI call, binary argument, integer result / direct call | 13.4 | 1.00 | 0.00 | 12.3 | 1.00 | 0.00 | 1.1 | 1.0 | - | 0.00 | 0.00 | `direct_phash2` (equivalent) | direct erlang:phash2(S) in a try (BT-4759), behind an is_number/is_atom/is_pid/is_binary argument guard: the raw Binary argument passes is_binary and needs no unwrap_string_args (a tagged String literal would fail the guard and take the direct_call/4 fallback); errors go to ffi_call_raised/8 |
| 13c | FFI call, {ok, V} result / direct call | 10.6 | 4.05 | 10.0 | 7.21 | 1.01 | 3.00 | 1.5 | 4.0 | 3.3 | 3.04 | 7.00 | `direct_maps_find` (equivalent) | direct maps:find(K, D) in a try (BT-4770), behind an is_number/is_atom/is_pid argument guard (plus is_map for the Dictionary D): the {ok, V} result is wrapped to Result inline (beamtalk_result:from_tagged_tuple/1, ADR 0076); errors go to ffi_call_raised/8 |
| 13d | FFI call, ok-atom result / apply | 5.93 | 5.03 | 7.00 | 5.28 | 2.00 | 0.00 | 1.1 | 2.5 | - | 3.03 | 7.00 | `apply_ffi_ok` (equivalent) | direct vs_ffi:ffi_ok() in a try (BT-4770): the package's own native/ spec proves the bare ok, wrapped to Result inline; errors go to ffi_call_raised/8 |
| 14a | typed Tuple at: / elem(t, 0) | 2.95 | 3.00 | 0.00 | 0.18 | 0.00 | 0.00 | - | - | - | 3.00 | 0.00 | `tuple_elem` (equivalent) | is_tuple-guarded direct Tuple:dispatch/3 (BT-4294); 'at:' reads an in-range element inline (BT-4400) |
| 14b | class reference: last := VbPoint / Point | 16.3 | 1.00 | 0.00 | 2.86 | 0.00 | 0.00 | 5.7 | - | - | 1.00 | 0.00 | `module_ref` (equivalent) | class reference per use: whereis of the compile-time registered name + module_name_safe (BT-4295) |
| 15a | DynamicSupervisor startChild + terminateChild / start_child + terminate_child | 5221 | 362 | 464 | 3150 | 277 | 317 | 1.7 | 1.3 | 1.5 | 85.3 | 147 | `pool_start_terminate` (equivalent) | DynamicSupervisor:startChild -> beamtalk_supervisor:startChild (pool class + maxChildren read from the supervisor dictionary, supervisor:start_child, SupervisionChildAdded/ActorSpawned announcements skipped when no system-bus subscription can match (no matching subscriber)) + terminateChild |
| 15b | capped (maxChildren: 8) DynamicSupervisor startChild + terminateChild / max_children: 8 | 6936 | 410 | 574 | 3171 | 277 | 317 | 2.2 | 1.5 | 1.8 | 133 | 257 | `pool_start_terminate` (equivalent) | as 15a, with the atomic maxChildren cap: capacity token, monitor and slot release per child |
| 16a | async actor start: spawnMonitoredAsync + continueWith: #run + stopWith: + DOWN / GenServer async start + handle_continue + stop | 2744 | 41.2 | 42.0 | 783 | 20.0 | 21.0 | 3.5 | 2.1 | 2.0 | 21.2 | 21.0 | `gen_async_run` (equivalent) | VbRunner spawnMonitoredAsync -> beamtalk_actor_ffi:doSpawnMonitoredAsync (spawn_opt monitor, enter_loop, initialize, handle_continue #run, stopWith:); the caller waits for the DOWN (BT-4845) |
| 16b | as 16a, spawnMonitoredAsyncWith: / GenServer async start + handle_continue + stop | 2751 | 41.2 | 42.0 | 784 | 20.0 | 21.0 | 3.5 | 2.1 | 2.0 | 21.2 | 21.0 | `gen_async_run` (equivalent) | as 16a through spawnMonitoredAsyncWith: |
| 16c | plain Actor spawn + stop / GenServer.start + stop | 3417 | 97.2 | 144 | 1683 | 73.2 | 83.0 | 2.0 | 1.3 | 1.7 | 24.1 | 61.0 | `gen_start_stop` (equivalent) | VbCounter spawn (synchronous start, init ack) + stop |
| 16d | 100 async actor starts in flight, then all DOWNs / 100 GenServer async starts | 266404 | 3354 | 4487 | 68519 | 2154 | 2300 | 3.9 | 1.6 | 2.0 | 1199 | 2187 | `gen_async_run_batch` (equivalent) | as 16a, but 100 actors are started before any DOWN is awaited (one operation is the batch) |

### Elixir alternates (net ns / red / words)

| Row | Elixir | Kind | ns | red | words |
|---|---|---|--:|--:|--:|
| 0 | `baseline` | floor | 0.00 | 0.00 | 0.00 |
| 0b | `baseline` | floor | -0.03 | 0.00 | 0.00 |
| 1a | `getter_dot` | equivalent | 1.33 | 0.00 | 0.00 |
| 1a | `getter_fun` | equivalent | 1.28 | 2.00 | 0.00 |
| 1a | `getter_match` | equivalent | 0.79 | 0.00 | 0.00 |
| 1b | `getter_dot` | equivalent | 1.35 | 0.00 | 0.00 |
| 1c | `point_sum` | equivalent | 1.31 | 2.00 | 0.00 |
| 2a | `with_x` | equivalent | 31.4 | 0.00 | 6.00 |
| 2b | `construct` | equivalent | 1.91 | 0.03 | 6.00 |
| 2c | `construct_map` | equivalent | 37.2 | 26.0 | 36.0 |
| 2c | `construct` | equivalent | 2.00 | 0.03 | 6.00 |
| 2d | `mapset_new` | equivalent | 3.09 | 0.00 | 0.00 |
| 2e | `construct` | equivalent | 1.78 | 0.03 | 6.00 |
| 3a | `remote_call` | equivalent | 0.91 | 2.00 | 0.00 |
| 3b | `remote_call` | equivalent | 13.3 | 2.00 | 0.00 |
| 3c | `remote_call` | equivalent | 13.3 | 2.00 | 0.00 |
| 3d | `dyn_remote_call` | equivalent | 16.7 | 2.00 | 0.00 |
| 3d | `remote_call` | equivalent | 13.5 | 2.00 | 0.00 |
| 3e | `remote_call` | equivalent | 12.8 | 2.00 | 0.00 |
| 3k | `remote_const_int` | equivalent | 1.13 | 2.00 | 0.00 |
| 3k | `module_attr_int` | equivalent | -0.10 | 0.00 | 0.00 |
| 3l | `remote_const_string` | equivalent | 1.04 | 2.00 | 0.00 |
| 3l | `module_attr_string` | equivalent | -0.12 | 0.00 | 0.00 |
| 3m | `remote_const_atom` | equivalent | 1.13 | 2.00 | 0.00 |
| 3m | `module_attr_atom` | equivalent | -0.03 | 0.00 | 0.00 |
| 4a | `getter_dot` | equivalent | 1.34 | 0.00 | 0.00 |
| 4b | `protocol` | equivalent | 7.98 | 7.00 | 0.00 |
| 4b | `apply3` | equivalent | 5.70 | 2.00 | 0.00 |
| 4b | `dyn_module` | equivalent | 5.76 | 2.00 | 0.00 |
| 4c | `square_area` | equivalent | 1.29 | 2.00 | 0.00 |
| 4c | `protocol` | equivalent | 7.34 | 7.00 | 0.00 |
| 5a | `delegate` | equivalent | 1.49 | 3.00 | 0.00 |
| 5b | `delegate_via_self` | equivalent | 1.76 | 4.00 | 0.00 |
| 5c | `has_key` | equivalent | 9.24 | 0.00 | 0.00 |
| 6a | `fun_call` | equivalent | 0.85 | 2.00 | 0.00 |
| 6b | `enum_reduce_sum` | equivalent | 295 | 303 | 0.00 |
| 6b | `lists_foldl` | equivalent | 284 | 302 | 0.00 |
| 6c | `enum_each` | equivalent | 292 | 303 | 0.00 |
| 6d | `enum_map` | equivalent | 793 | 404 | 200 |
| 6e | `enum_reduce_sum` | equivalent | 290 | 303 | 0.00 |
| 6e | `lists_foldl` | equivalent | 267 | 302 | 0.00 |
| 6f | `enum_map_counting` | equivalent | 1149 | 413 | 803 |
| 6g | `enum_filter_counting` | equivalent | 539 | 315 | 500 |
| 6h | `map_collect_counting` | equivalent | 4520 | 1166 | 3714 |
| 7a | `gen_call` | equivalent | 582 | 37.2 | 56.0 |
| 7b | `gen_update` | equivalent | 576 | 37.2 | 56.0 |
| 7c | `gen_cast` | equivalent | 113 | 18.5 | 12.0 |
| 7d | `gen_probe` | equivalent | 585 | 37.2 | 56.0 |
| 7e | `gen_via_self` | equivalent | 585 | 42.2 | 56.0 |
| 7f | `gen_via_self` | equivalent | 582 | 41.2 | 56.0 |
| 7g | `gen_sum_of` | equivalent | 577 | 37.2 | 56.0 |
| 8a | `try_no_raise` | equivalent | 3.26 | 0.00 | 0.00 |
| 8b | `try_raise` | equivalent | 89.2 | 13.1 | 36.0 |
| 9a | `ok_match` | equivalent | 4.32 | 2.01 | 3.00 |
| 9b | `ok_is_ok` | equivalent | 0.15 | 0.00 | 0.00 |
| 10a | `map_put` | equivalent | 5.46 | 1.01 | 6.00 |
| 10b | `map_get` | equivalent | 1.57 | 3.00 | 0.00 |
| 10c | `list_append` | equivalent | 161 | 4.69 | 200 |
| 10d | `list_member` | equivalent | 54.0 | 8.00 | 0.00 |
| 10e | `binary_concat` | equivalent | 44.4 | 0.04 | 8.00 |
| 11a | `sum_recursive` | equivalent | 55.4 | 102 | 0.00 |
| 11a | `sum_reduce_range` | equivalent | 174 | 252 | 0.00 |
| 11b | `add` | equivalent | 0.05 | 0.00 | 0.00 |
| 11c | `add` | equivalent | 0.28 | 0.00 | 0.00 |
| 11d | `if_else` | equivalent | 0.30 | 0.00 | 0.00 |
| 11e | `less` | equivalent | 0.23 | 0.00 | 0.00 |
| 11f | `while_to` | equivalent | 3.31 | 7.00 | 0.00 |
| 11g | `max_of` | equivalent | 0.16 | 0.00 | 0.00 |
| 11h | `lit_less` | equivalent | 0.02 | 0.00 | 0.00 |
| 11i | `less_ab` | equivalent | 0.21 | 0.00 | 0.00 |
| 11j | `less_ab` | equivalent | 0.22 | 0.00 | 0.00 |
| 11k | `lit_add` | equivalent | 0.24 | 0.00 | 0.00 |
| 11m | `lit_str_less` | equivalent | 6.29 | 0.00 | 0.00 |
| 11n | `less_ab` | equivalent | 0.38 | 0.00 | 0.00 |
| 11p | `less_ab` | equivalent | 0.36 | 0.00 | 0.00 |
| 11o | `lit_sym_less` | equivalent | 1.73 | 0.00 | 0.00 |
| 11l | `gen_spin` | equivalent | 609 | 45.2 | 80.0 |
| 12a | `struct_of` | equivalent | 1.55 | 0.00 | 0.00 |
| 12b | `is_struct_check` | equivalent | 8.03 | 0.00 | 0.00 |
| 12c | `is_binary_check` | equivalent | 0.95 | 0.00 | 0.00 |
| 13a | `direct_phash2` | equivalent | 7.87 | 1.00 | 0.00 |
| 13a | `apply_phash2` | equivalent | 7.92 | 1.00 | 0.00 |
| 13b | `direct_integer_to_binary` | equivalent | 10.1 | 1.01 | 3.00 |
| 13b | `apply_integer_to_binary` | equivalent | 9.89 | 1.01 | 3.00 |
| 13e | `direct_phash2` | equivalent | 12.3 | 1.00 | 0.00 |
| 13e | `apply_phash2` | equivalent | 12.6 | 1.00 | 0.00 |
| 13c | `direct_maps_find` | equivalent | 7.21 | 1.01 | 3.00 |
| 13c | `apply_maps_find` | equivalent | 7.41 | 1.01 | 3.00 |
| 13d | `apply_ffi_ok` | equivalent | 5.28 | 2.00 | 0.00 |
| 14a | `tuple_elem` | equivalent | 0.18 | 0.00 | 0.00 |
| 14b | `module_ref` | equivalent | 2.86 | 0.00 | 0.00 |
| 15a | `pool_start_terminate` | equivalent | 3150 | 277 | 317 |
| 15b | `pool_start_terminate` | equivalent | 3171 | 277 | 317 |
| 16a | `gen_async_run` | equivalent | 783 | 20.0 | 21.0 |
| 16a | `gen_start_monitor_run` | equivalent | 953 | 35.3 | 55.0 |
| 16a | `spawn_monitor_exit` | floor | 520 | 10.0 | 17.0 |
| 16b | `gen_async_run` | equivalent | 784 | 20.0 | 21.0 |
| 16b | `gen_start_monitor_run` | equivalent | 963 | 35.3 | 55.0 |
| 16b | `spawn_monitor_exit` | floor | 523 | 10.0 | 17.0 |
| 16c | `gen_start_stop` | equivalent | 1683 | 73.2 | 83.0 |
| 16d | `gen_async_run_batch` | equivalent | 68519 | 2154 | 2300 |
| 16d | `spawn_monitor_batch` | floor | 42810 | 1186 | 1900 |

### Raw (not net): baseline and caller-only share

| Row | Side | Fun | ns | red | words | caller red | caller words |
|---|---|---|--:|--:|--:|--:|--:|
| 0 | bt | baseline: | 4.98 | 1.00 | 0.00 | 1.00 | 0.00 |
| 0 | ex | baseline | 5.02 | 1.00 | 0.00 | 1.00 | 0.00 |
| 0b | bt | loopNoAssign: | 6.09 | 4.01 | 2.00 | 4.01 | 2.00 |
| 0b | ex | baseline | 5.00 | 1.00 | 0.00 | 1.00 | 0.00 |
| 1a | bt | getterSealed:p: | 7.83 | 4.00 | 0.00 | 4.00 | 0.00 |
| 1a | ex | getter_dot | 6.35 | 1.00 | 0.00 | 1.00 | 0.00 |
| 1a | ex | getter_fun | 6.30 | 3.00 | 0.00 | 3.00 | 0.00 |
| 1a | ex | getter_match | 5.81 | 1.00 | 0.00 | 1.00 | 0.00 |
| 1b | bt | getterOpen:p: | 8.23 | 4.00 | 0.00 | 4.00 | 0.00 |
| 1b | ex | getter_dot | 6.37 | 1.00 | 0.00 | 1.00 | 0.00 |
| 1c | bt | sumSealed:p: | 9.26 | 4.00 | 0.00 | 4.00 | 0.00 |
| 1c | ex | point_sum | 6.33 | 3.00 | 0.00 | 3.00 | 0.00 |
| 2a | bt | withX:p: | 11.9 | 5.01 | 6.00 | 5.01 | 6.00 |
| 2a | ex | with_x | 36.5 | 1.00 | 6.00 | 1.00 | 6.00 |
| 2b | bt | construct:a: | 26.1 | 4.03 | 6.00 | 4.03 | 6.00 |
| 2b | ex | construct | 6.93 | 1.03 | 6.00 | 1.03 | 6.00 |
| 2c | bt | constructMap:a: | 148 | 54.1 | 49.0 | 54.1 | 49.0 |
| 2c | ex | construct | 7.02 | 1.03 | 6.00 | 1.03 | 6.00 |
| 2c | ex | construct_map | 42.2 | 27.0 | 36.0 | 27.0 | 36.0 |
| 2d | bt | constructBag: | 29.6 | 7.00 | 0.00 | 7.00 | 0.00 |
| 2d | ex | mapset_new | 8.12 | 1.00 | 0.00 | 1.00 | 0.00 |
| 2e | bt | constructLeaf:a: | 83.2 | 16.1 | 29.0 | 16.1 | 29.0 |
| 2e | ex | construct | 6.81 | 1.03 | 6.00 | 1.03 | 6.00 |
| 3a | bt | classSealedMethod: | 13.4 | 4.00 | 0.00 | 4.00 | 0.00 |
| 3a | ex | remote_call | 5.93 | 3.00 | 0.00 | 3.00 | 0.00 |
| 3b | bt | sealedClassMethod: | 30.5 | 4.00 | 0.00 | 4.00 | 0.00 |
| 3b | ex | remote_call | 18.4 | 3.00 | 0.00 | 3.00 | 0.00 |
| 3c | bt | openClassMethod: | 38.2 | 4.00 | 0.00 | 4.00 | 0.00 |
| 3c | ex | remote_call | 18.3 | 3.00 | 0.00 | 3.00 | 0.00 |
| 3d | bt | dynClassMethod:c: | 89.0 | 29.0 | 37.0 | 29.0 | 37.0 |
| 3d | ex | dyn_remote_call | 21.7 | 3.00 | 0.00 | 3.00 | 0.00 |
| 3d | ex | remote_call | 18.5 | 3.00 | 0.00 | 3.00 | 0.00 |
| 3e | bt | inheritedClassMethod: | 93.7 | 27.1 | 34.0 | 27.1 | 34.0 |
| 3e | ex | remote_call | 17.9 | 3.00 | 0.00 | 3.00 | 0.00 |
| 3k | bt | intConstant: | 13.1 | 2.00 | 0.00 | 2.00 | 0.00 |
| 3k | ex | module_attr_int | 4.92 | 1.00 | 0.00 | 1.00 | 0.00 |
| 3k | ex | remote_const_int | 6.15 | 3.00 | 0.00 | 3.00 | 0.00 |
| 3l | bt | stringConstant: | 26.2 | 2.00 | 0.00 | 2.00 | 0.00 |
| 3l | ex | module_attr_string | 4.91 | 1.00 | 0.00 | 1.00 | 0.00 |
| 3l | ex | remote_const_string | 6.06 | 3.00 | 0.00 | 3.00 | 0.00 |
| 3m | bt | symbolConstant: | 16.3 | 2.00 | 0.00 | 2.00 | 0.00 |
| 3m | ex | module_attr_atom | 4.99 | 1.00 | 0.00 | 1.00 | 0.00 |
| 3m | ex | remote_const_atom | 6.15 | 3.00 | 0.00 | 3.00 | 0.00 |
| 4a | bt | dynGetter:o: | 40.6 | 10.0 | 4.00 | 10.0 | 4.00 |
| 4a | ex | getter_dot | 6.37 | 1.00 | 0.00 | 1.00 | 0.00 |
| 4b | bt | dynArea:o: | 40.8 | 10.0 | 4.00 | 10.0 | 4.00 |
| 4b | ex | apply3 | 10.7 | 3.00 | 0.00 | 3.00 | 0.00 |
| 4b | ex | dyn_module | 10.8 | 3.00 | 0.00 | 3.00 | 0.00 |
| 4b | ex | protocol | 13.0 | 8.00 | 0.00 | 8.00 | 0.00 |
| 4c | bt | typedArea:s: | 7.76 | 4.00 | 0.00 | 4.00 | 0.00 |
| 4c | ex | protocol | 12.4 | 8.00 | 0.00 | 8.00 | 0.00 |
| 4c | ex | square_area | 6.31 | 3.00 | 0.00 | 3.00 | 0.00 |
| 5a | bt | inherited:s: | 8.31 | 5.00 | 0.00 | 5.00 | 0.00 |
| 5a | ex | delegate | 6.52 | 4.00 | 0.00 | 4.00 | 0.00 |
| 5b | bt | inheritedViaSelf:s: | 10.1 | 7.00 | 0.00 | 7.00 | 0.00 |
| 5b | ex | delegate_via_self | 6.78 | 5.00 | 0.00 | 5.00 | 0.00 |
| 5c | bt | hasField:s: | 66.6 | 10.0 | 4.00 | 10.0 | 4.00 |
| 5c | ex | has_key | 14.3 | 1.00 | 0.00 | 1.00 | 0.00 |
| 6a | bt | blockValue:blk: | 6.07 | 3.00 | 0.00 | 3.00 | 0.00 |
| 6a | ex | fun_call | 5.87 | 3.00 | 0.00 | 3.00 | 0.00 |
| 6b | bt | doSum:list: | 215 | 303 | 0.00 | 303 | 0.00 |
| 6b | ex | enum_reduce_sum | 300 | 304 | 0.00 | 304 | 0.00 |
| 6b | ex | lists_foldl | 289 | 303 | 0.00 | 303 | 0.00 |
| 6c | bt | doNoAssign:list: | 330 | 304 | 0.00 | 304 | 0.00 |
| 6c | ex | enum_each | 297 | 304 | 0.00 | 304 | 0.00 |
| 6d | bt | collect:list: | 655 | 404 | 200 | 404 | 200 |
| 6d | ex | enum_map | 798 | 405 | 200 | 405 | 200 |
| 6e | bt | inject:list: | 205 | 303 | 0.00 | 303 | 0.00 |
| 6e | ex | enum_reduce_sum | 295 | 304 | 0.00 | 304 | 0.00 |
| 6e | ex | lists_foldl | 272 | 303 | 0.00 | 303 | 0.00 |
| 6f | bt | collectWriting:list: | 562 | 317 | 703 | 317 | 703 |
| 6f | ex | enum_map_counting | 1154 | 414 | 803 | 414 | 803 |
| 6g | bt | selectWriting:list: | 549 | 316 | 503 | 316 | 503 |
| 6g | ex | enum_filter_counting | 544 | 316 | 500 | 316 | 500 |
| 6h | bt | dictCollectWriting:d: | 7640 | 2400 | 3513 | 2400 | 3513 |
| 6h | ex | map_collect_counting | 4525 | 1167 | 3714 | 1167 | 3714 |
| 7a | bt | actorCall:c: | 750 | 89.0 | 133 | 34.0 | 62.0 |
| 7a | ex | gen_call | 587 | 38.2 | 56.0 | 17.2 | 33.0 |
| 7b | bt | actorUpdate:c: | 787 | 92.0 | 147 | 34.0 | 62.0 |
| 7b | ex | gen_update | 581 | 38.2 | 56.0 | 17.2 | 33.0 |
| 7c | bt | actorCast:c: | 273 | 67.6 | 72.0 | 24.1 | 17.0 |
| 7c | ex | gen_cast | 118 | 19.5 | 12.0 | 7.02 | 3.00 |
| 7d | bt | actorProbe:c: | 760 | 95.0 | 136 | 34.0 | 62.0 |
| 7d | ex | gen_probe | 590 | 38.2 | 56.0 | 17.2 | 33.0 |
| 7e | bt | actorViaSelfSub:c: | 965 | 148 | 202 | 34.0 | 62.0 |
| 7e | ex | gen_via_self | 590 | 43.2 | 56.0 | 17.2 | 33.0 |
| 7f | bt | actorViaSelf:c: | 851 | 114 | 178 | 34.0 | 62.0 |
| 7f | ex | gen_via_self | 587 | 42.2 | 56.0 | 17.2 | 33.0 |
| 7g | bt | actorSumOf:c: | 779 | 95.0 | 143 | 34.0 | 64.0 |
| 7g | ex | gen_sum_of | 582 | 38.2 | 56.0 | 17.2 | 33.0 |
| 8a | bt | onDoNoRaise: | 16.6 | 4.00 | 0.00 | 4.00 | 0.00 |
| 8a | ex | try_no_raise | 8.28 | 1.00 | 0.00 | 1.00 | 0.00 |
| 8b | bt | onDoRaise: | 276 | 91.2 | 167 | 91.2 | 167 |
| 8b | ex | try_raise | 94.3 | 14.1 | 36.0 | 14.1 | 36.0 |
| 9a | bt | resultOk: | 32.3 | 15.1 | 12.0 | 15.1 | 12.0 |
| 9a | ex | ok_match | 9.34 | 3.01 | 3.00 | 3.01 | 3.00 |
| 9b | bt | resultIsOk:r: | 9.04 | 4.00 | 0.00 | 4.00 | 0.00 |
| 9b | ex | ok_is_ok | 5.17 | 1.00 | 0.00 | 1.00 | 0.00 |
| 10a | bt | dictPut:d: | 14.7 | 5.01 | 10.0 | 5.01 | 10.0 |
| 10a | ex | map_put | 10.5 | 2.01 | 6.00 | 2.01 | 6.00 |
| 10b | bt | dictAt:d: | 10.1 | 4.00 | 0.00 | 4.00 | 0.00 |
| 10b | ex | map_get | 6.59 | 4.00 | 0.00 | 4.00 | 0.00 |
| 10c | bt | listAdd:list: | 164 | 8.70 | 202 | 8.70 | 202 |
| 10c | ex | list_append | 166 | 5.69 | 200 | 5.69 | 200 |
| 10d | bt | listIncludes:list: | 58.0 | 10.0 | 0.00 | 10.0 | 0.00 |
| 10d | ex | list_member | 59.0 | 9.00 | 0.00 | 9.00 | 0.00 |
| 10e | bt | stringConcat:s: | 29.0 | 10.1 | 11.0 | 10.1 | 11.0 |
| 10e | ex | binary_concat | 49.4 | 1.04 | 8.00 | 1.04 | 8.00 |
| 11a | bt | sumToDo: | 95.3 | 103 | 7.00 | 103 | 7.00 |
| 11a | ex | sum_recursive | 60.4 | 103 | 0.00 | 103 | 0.00 |
| 11a | ex | sum_reduce_range | 179 | 253 | 0.00 | 253 | 0.00 |
| 11b | bt | add:a: | 4.97 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11b | ex | add | 5.08 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11c | bt | addUntyped:a: | 6.28 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11c | ex | add | 5.30 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11d | bt | ifTrueIfFalse:a: | 6.33 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11d | ex | if_else | 5.33 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11e | bt | lessTyped:a: | 6.26 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11e | ex | less | 5.25 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11f | bt | whileTyped:a: | 15.4 | 20.0 | 7.00 | 20.0 | 7.00 |
| 11f | ex | while_to | 8.33 | 8.00 | 0.00 | 8.00 | 0.00 |
| 11g | bt | maxTyped:a: | 8.03 | 5.00 | 0.00 | 5.00 | 0.00 |
| 11g | ex | max_of | 5.18 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11h | bt | litLess:b: | 6.18 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11h | ex | lit_less | 5.05 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11i | bt | untypedLess:a:b: | 6.36 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11i | ex | less_ab | 5.23 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11j | bt | typedLess:a:b: | 6.28 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11j | ex | less_ab | 5.24 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11k | bt | litAdd:b: | 6.29 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11k | ex | lit_add | 5.27 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11l | bt | actorSpin:c: | 875 | 97.2 | 217 | 34.0 | 62.0 |
| 11l | ex | gen_spin | 614 | 46.2 | 80.0 | 17.2 | 33.0 |
| 11m | bt | litStrLess:b: | 13.7 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11m | ex | lit_str_less | 11.3 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11n | bt | untypedStrLess:a:b: | 16.1 | 11.0 | 2.00 | 11.0 | 2.00 |
| 11n | ex | less_ab | 5.41 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11o | bt | litSymLess:b: | 15.2 | 8.01 | 2.00 | 8.01 | 2.00 |
| 11o | ex | lit_sym_less | 6.75 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11p | bt | typedStrLess:a:b: | 6.25 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11p | ex | less_ab | 5.38 | 1.00 | 0.00 | 1.00 | 0.00 |
| 12a | bt | classOf:p: | 13.4 | 2.02 | 4.00 | 2.02 | 4.00 |
| 12a | ex | struct_of | 6.58 | 1.00 | 0.00 | 1.00 | 0.00 |
| 12b | bt | isKindOf:p: | 90.7 | 16.1 | 15.0 | 16.1 | 15.0 |
| 12b | ex | is_struct_check | 13.1 | 1.00 | 0.00 | 1.00 | 0.00 |
| 12c | bt | isKindOfBuiltin:s: | 20.8 | 3.00 | 0.00 | 3.00 | 0.00 |
| 12c | ex | is_binary_check | 5.97 | 1.00 | 0.00 | 1.00 | 0.00 |
| 13a | bt | ffiInt:a: | 13.3 | 2.00 | 0.00 | 2.00 | 0.00 |
| 13a | ex | apply_phash2 | 12.9 | 2.00 | 0.00 | 2.00 | 0.00 |
| 13a | ex | direct_phash2 | 12.9 | 2.00 | 0.00 | 2.00 | 0.00 |
| 13b | bt | ffiBinary:a: | 15.6 | 2.00 | 3.00 | 2.00 | 3.00 |
| 13b | ex | apply_integer_to_binary | 14.9 | 2.01 | 3.00 | 2.01 | 3.00 |
| 13b | ex | direct_integer_to_binary | 15.2 | 2.01 | 3.00 | 2.01 | 3.00 |
| 13c | bt | ffiOkTuple:d: | 15.6 | 5.05 | 10.0 | 5.05 | 10.0 |
| 13c | ex | apply_maps_find | 12.4 | 2.01 | 3.00 | 2.01 | 3.00 |
| 13c | ex | direct_maps_find | 12.2 | 2.01 | 3.00 | 2.01 | 3.00 |
| 13d | bt | ffiOk: | 10.9 | 6.03 | 7.00 | 6.03 | 7.00 |
| 13d | ex | apply_ffi_ok | 10.3 | 3.00 | 0.00 | 3.00 | 0.00 |
| 13e | bt | ffiBinaryArg:s: | 18.4 | 2.00 | 0.00 | 2.00 | 0.00 |
| 13e | ex | apply_phash2 | 17.6 | 2.00 | 0.00 | 2.00 | 0.00 |
| 13e | ex | direct_phash2 | 17.3 | 2.00 | 0.00 | 2.00 | 0.00 |
| 14a | bt | tupleAt:t: | 7.93 | 4.00 | 0.00 | 4.00 | 0.00 |
| 14a | ex | tuple_elem | 5.20 | 1.00 | 0.00 | 1.00 | 0.00 |
| 14b | bt | classReference: | 21.3 | 2.00 | 0.00 | 2.00 | 0.00 |
| 14b | ex | module_ref | 7.88 | 1.00 | 0.00 | 1.00 | 0.00 |
| 15a | bt | poolStartTerminate:pool: | 5226 | 363 | 464 | 201 | 256 |
| 15a | ex | pool_start_terminate | 3155 | 278 | 317 | 75.2 | 58.0 |
| 15b | bt | cappedPoolStartTerminate:pool: | 6941 | 411 | 574 | 214 | 305 |
| 15b | ex | pool_start_terminate | 3176 | 278 | 317 | 75.2 | 58.0 |
| 16a | bt | asyncStartRun: | 2749 | 42.2 | 42.0 | 42.2 | 42.0 |
| 16a | ex | gen_async_run | 788 | 21.0 | 21.0 | 21.0 | 21.0 |
| 16a | ex | gen_start_monitor_run | 958 | 36.3 | 55.0 | 36.3 | 55.0 |
| 16a | ex | spawn_monitor_exit | 525 | 11.0 | 17.0 | 11.0 | 17.0 |
| 16b | bt | asyncStartRunWith: | 2756 | 42.2 | 42.0 | 42.2 | 42.0 |
| 16b | ex | gen_async_run | 789 | 21.0 | 21.0 | 21.0 | 21.0 |
| 16b | ex | gen_start_monitor_run | 968 | 36.3 | 55.0 | 36.3 | 55.0 |
| 16b | ex | spawn_monitor_exit | 528 | 11.0 | 17.0 | 11.0 | 17.0 |
| 16c | bt | spawnStop: | 3422 | 98.2 | 144 | 98.2 | 144 |
| 16c | ex | gen_start_stop | 1688 | 74.2 | 83.0 | 74.2 | 83.0 |
| 16d | bt | asyncStartBatch: | 266409 | 3355 | 4487 | 3355 | 4487 |
| 16d | ex | gen_async_run_batch | 68524 | 2155 | 2300 | 2155 | 2300 |
| 16d | ex | spawn_monitor_batch | 42815 | 1187 | 1900 | 1187 | 1900 |
