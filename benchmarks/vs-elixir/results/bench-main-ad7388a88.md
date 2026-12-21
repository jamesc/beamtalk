# Full run on main at `ad7388a88` (2026-12-21)

Every row, 7 rounds: `just bench-vs-elixir` with the repo's `dist/bin/beamtalk`
(`0.10.0-dev+ad7388a88`), BEAM built with `--optimize`. Load average was about
4.4 during the run, so treat small differences as noise. Geometric mean of the
BT/EX ns ratio over the 81 rows with an Elixir time above 0.5 ns: 3.2x.

```text
# otp 28, erts 16.4, elixir 1.20.1, schedulers 18
# load average: 22:31  up 32 days, 21:12, 3 users, load averages: 4.38 4.13 3.20
# beamtalk BEAM profile: optimized (beamtalk build --optimize)
# rounds 7
# load average after: 22:31  up 32 days, 21:12, 3 users, load averages: 4.68 4.21 3.26
```

## Results (median of rounds, net of each side's loop baseline)

| Row | Operation | BT ns | BT red | BT words | EX ns | EX red | EX words | ns x | red x | words x | +red | +words | Elixir side | Beamtalk compiles to |
|---|---|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|---|---|
| 0 | loop overhead (subtracted) | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | `baseline` (floor) | letrec loop, last threaded as a loop argument |
| 0b | timesRepeat: whose block assigns nothing | 2.69 | 3.02 | 2.00 | -0.09 | 0.00 | 0.00 | - | - | - | 3.02 | 2.00 | `baseline` (floor) | send(N, 'timesRepeat:', [fun]); Integer>>timesRepeat: dispatches ifTrue:ifFalse: per step |
| 1a | getter on a sealed Value: p x / p.x | 3.75 | 3.00 | 0.00 | 1.48 | 0.00 | 0.00 | 2.5 | - | - | 3.00 | 0.00 | `getter_dot` (equivalent) | tag-guarded direct VbPoint:dispatch/3 (BT-4069); mismatch falls back to send/3 |
| 1b | getter on an open Value: p x / p.x | 3.88 | 3.00 | 0.00 | 1.52 | 0.00 | 0.00 | 2.6 | - | - | 3.00 | 0.00 | `getter_dot` (equivalent) | send(P, x, []) -> classify, tagged-map class lookup (ETS + cache), Mod:dispatch/3 (open receiver stays dynamic) |
| 1c | method on a sealed Value: p sum / Point.sum(p) | 4.96 | 3.00 | 0.00 | 1.83 | 2.00 | 0.00 | 2.7 | 1.5 | - | 1.00 | 0.00 | `point_sum` (equivalent) | send(P, sum, []), same path as 1a |
| 2a | functional update: p withX: 3 / %{p \| x: 3} | 8.45 | 4.01 | 6.00 | 32.4 | 0.00 | 6.00 | 0.3 | - | 1.0 | 4.01 | 0.00 | `with_x` (equivalent) | send(P, 'withX:', [3]), same path as 1a + maps:put |
| 2b | construct: VbPoint x: a y: 4 / %Point{x: a, y: 4} | 13.9 | 3.06 | 6.00 | 2.90 | 0.05 | 6.00 | 4.8 | - | 1.0 | 3.01 | 0.00 | `construct` (equivalent) | whereis_class + class_send: gen_server:call into the VbPoint class process |
| 2c | construct via new: VbPoint new: #{#x => a, #y => 4} / struct!(Point, %{x: a, y: 4}) | 138 | 51.3 | 49.0 | 32.3 | 26.0 | 36.0 | 4.3 | 2.0 | 1.4 | 25.2 | 13.0 | `construct_map` (equivalent) | class_send('new:') -> direct constructor: VbPoint:new/1 in the caller -> check_init_args/5, declared fields from one {declared_fields, C} derived-cache hit (BT-4281) |
| 2d | construct an indirect stdlib Value: Bag new / MapSet.new() | 15.4 | 6.00 | 0.00 | -0.04 | 0.00 | 0.00 | - | - | - | 6.00 | 0.00 | `mapset_new` (equivalent) | guarded static `new` (BT-4409): one persistent_term:get of the class's static call key, its {bt@stdlib@bag, new, Tag} target matched in the map (BT-4442), then bt@stdlib@bag:new() in the caller (BT-4132 anchors indirect Values) |
| 2e | keyword construct, indirect user Value: VbLeaf w: a / %Point{x: a, y: 4} | 82.8 | 14.3 | 29.0 | 2.59 | 0.05 | 6.00 | 32.0 | - | 4.8 | 14.2 | 23.0 | `construct` (equivalent) | guarded direct keyword constructor: one persistent_term:get of the static call key, then VbLeaf:'w:'(ClassRef, A) (BT-4132) |
| 3a | `class sealed` method, sealed class / Mod.fun(arg) | 9.12 | 3.00 | 0.00 | 1.56 | 2.00 | 0.00 | 5.9 | 1.5 | - | 1.00 | 0.00 | `remote_call` (equivalent) | guarded direct call: one persistent_term:get of the class's static call key (an atom), its {Mod, Fun, Tag} target matched in the map to ClassRef (BT-4316, BT-4442), then Mod:'class_double:'(ClassRef, 21) |
| 3b | class method, sealed class / Mod.fun(arg) | 9.88 | 3.00 | 0.00 | 1.48 | 2.00 | 0.00 | 6.7 | 1.5 | - | 1.00 | 0.00 | `remote_call` (equivalent) | guarded direct call, as 3a: `class sealed` plays no part (ADR 0142, BT-4301) |
| 3c | class method, open class / Mod.fun(arg) | 12.6 | 3.00 | 0.00 | 1.48 | 2.00 | 0.00 | 8.5 | 1.5 | - | 1.00 | 0.00 | `remote_call` (equivalent) | guarded direct call, as 3a: open class (ADR 0142, BT-4301) |
| 3d | class method, class in a variable / mod.fun(arg) | 79.3 | 27.0 | 37.0 | 6.34 | 2.00 | 0.00 | 12.5 | 13.5 | - | 25.0 | 37.0 | `dyn_remote_call` (equivalent) | send(C, 'double:', [21]) -> class_send: runs in the caller (ADR 0142, BT-4300) |
| 3e | inherited class method, open stateless subclass / Mod.fun(arg) | 91.5 | 25.2 | 34.0 | 1.37 | 2.00 | 0.00 | 67.0 | 12.6 | - | 23.2 | 34.0 | `remote_call` (equivalent) | whereis_class + class_send: inherited method resolved by the owner memo, runs in the caller (BT-4300) |
| 3k | integer class-side constant: Errs protocolError / Mod.const() | 12.2 | 1.00 | 0.00 | 1.58 | 2.00 | 0.00 | 7.7 | 0.5 | - | -1.00 | 0.00 | `remote_const_int` (equivalent) | folded constant: one persistent_term:get of the class's static call key, its {constant_value, 1, Mod, Fun, Tag} key matched in the map, then the literal 1 in place (BT-4363) |
| 3l | string class-side constant: Errs name / Mod.const() | 26.2 | 1.00 | 0.00 | 1.58 | 2.00 | 0.00 | 16.6 | 0.5 | - | -1.00 | 0.00 | `remote_const_string` (equivalent) | folded constant, as 3k: the key and the hit arm carry the tagged {'beamtalk_string', <<...>>} term (BT-4504) |
| 3m | symbol class-side constant: Errs tag / Mod.const() | 15.3 | 1.00 | 0.00 | 1.40 | 2.00 | 0.00 | 11.0 | 0.5 | - | -1.00 | 0.00 | `remote_const_atom` (equivalent) | folded constant, as 3k: the key and the hit arm carry the atom (BT-4504) |
| 4a | untyped receiver: o x / o.x | 35.1 | 6.04 | 4.00 | 1.61 | 0.00 | 0.00 | 21.8 | - | - | 6.04 | 4.00 | `getter_dot` (equivalent) | send(O, x, []) -> classify, tagged-map class lookup (per-process memo, BT-4623), Mod:dispatch/3 (untyped receiver stays dynamic) |
| 4b | untyped receiver: o area / protocol | 35.7 | 6.04 | 4.00 | 8.82 | 7.00 | 0.00 | 4.0 | 0.9 | - | -0.96 | 4.00 | `protocol` (equivalent) | send(O, area, []), same path as 4a |
| 4c | typed open Value: s area / Square.area(s) | 3.76 | 3.00 | 0.00 | 1.81 | 2.00 | 0.00 | 2.1 | 1.5 | - | 1.00 | 0.00 | `square_area` (equivalent) | send(S, area, []), same path as 4a (open class stays dynamic) |
| 5a | inherited method: s base / defdelegate | 4.25 | 4.00 | 0.00 | 2.11 | 3.00 | 0.00 | 2.0 | 1.3 | - | 1.00 | 0.00 | `delegate` (equivalent) | send(S, base, []): VbSub:dispatch/3 misses, extensions lookup, VbBase:dispatch/3 |
| 5b | self-send to inherited: s viaSelf / local call | 5.59 | 6.00 | 0.00 | 2.33 | 4.00 | 0.00 | 2.4 | 1.5 | - | 2.00 | 0.00 | `delegate_via_self` (equivalent) | send(S, viaSelf, []), then `self base` is a second full send |
| 5c | runtime-resolved method: s hasField: #v / Map.has_key? | 39.0 | 6.03 | 4.00 | 3.17 | 0.00 | 0.00 | 12.3 | - | - | 6.03 | 4.00 | `has_key` (equivalent) | send(S, 'hasField:', [v]) -> beamtalk_reflection:has_field/2 |
| 6a | block value: x / fun.(x) | 1.58 | 2.00 | 0.00 | 1.56 | 2.00 | 0.00 | 1.0 | 1.0 | - | 0.00 | 0.00 | `fun_call` (equivalent) | is_function(Blk, 1) guard, then apply Blk(41) |
| 6b | do: summing 100 elements / Enum.reduce | 200 | 302 | 0.00 | 252 | 303 | 0.00 | 0.8 | 1.0 | - | -1.00 | 0.00 | `enum_reduce_sum` (equivalent) | lists:foldl over a fun whose accumulator is the bare `sum` (BT-4116); + with coercion try |
| 6c | do: over 100, no assignment / Enum.each | 328 | 303 | 0.00 | 315 | 303 | 0.00 | 1.0 | 1.0 | - | 0.00 | 0.00 | `enum_each` (equivalent) | is_list guard, lists:foreach(fun) |
| 6d | collect: 100 elements / Enum.map | 590 | 403 | 200 | 788 | 404 | 200 | 0.7 | 1.0 | 1.0 | -1.01 | 0.00 | `enum_map` (equivalent) | is_list guard, lists:map(fun); * with is_number guard |
| 6e | inject:into: 100 elements / Enum.reduce | 203 | 302 | 0.00 | 299 | 303 | 0.00 | 0.7 | 1.0 | - | -1.00 | 0.00 | `enum_reduce_sum` (equivalent) | is_list guard, lists:foldl(fun); + with coercion try |
| 6f | collect: writing an outer local, 100 elements / Enum.map_reduce | 553 | 316 | 703 | 1141 | 414 | 803 | 0.5 | 0.8 | 0.9 | -98.0 | -100.0 | `enum_map_counting` (equivalent) | is_list guard, lists:foldl(fun) carrying {AccList, Count}; the fold result is reversed |
| 6g | select: writing an outer local, 100 elements / Enum.reduce | 546 | 315 | 503 | 552 | 315 | 500 | 1.0 | 1.0 | 1.0 | 0.05 | 3.00 | `enum_filter_counting` (equivalent) | as 6f, the item or nothing added per call |
| 6h | Dictionary collect: writing an outer local, 100 entries / Enum.reduce | 9157 | 2796 | 4506 | 4487 | 1165 | 3714 | 2.0 | 2.4 | 1.2 | 1631 | 791 | `map_collect_counting` (equivalent) | is_list guard, keyed_foldl/5: maps:to_list pairs, the same fold fun, one {K, Item} recorded per call; maps:from_list |
| 7a | actor sync read: c count / GenServer.call | 762 | 88.0 | 131 | 584 | 37.0 | 56.0 | 1.3 | 2.4 | 2.3 | 51.0 | 75.0 | `gen_call` (equivalent) | send(C, count, []) -> beamtalk_actor:sync_send, gen_server:call + telemetry/trace/ctx hooks both sides |
| 7b | actor state update: c increment / GenServer.call | 795 | 91.0 | 143 | 586 | 37.0 | 56.0 | 1.4 | 2.5 | 2.6 | 54.0 | 87.0 | `gen_update` (equivalent) | as 7a |
| 7c | actor cast: c increment! / GenServer.cast | 220 | 66.8 | 64.0 | 91.8 | 18.2 | 12.0 | 2.4 | 3.7 | 5.3 | 48.6 | 52.0 | `gen_cast` (equivalent) | beamtalk_message_dispatch:cast -> gen_server:cast + the same hooks |
| 7d | actor method doing self hasField: / GenServer.call | 759 | 94.0 | 134 | 583 | 37.0 | 56.0 | 1.3 | 2.5 | 2.4 | 57.0 | 78.0 | `gen_probe` (equivalent) | as 7a; in the actor `self hasField:` misses the module and walks the runtime method resolver |
| 7e | inherited actor method doing self increment / delegated GenServer.call | 956 | 145 | 194 | 593 | 42.0 | 56.0 | 1.6 | 3.5 | 3.5 | 103 | 138 | `gen_via_self` (equivalent) | as 7a; the subclass's dispatch/4 default arm takes the memoised inherited_target/2 verdict to the owner (BT-4280) |
| 7f | actor method doing self increment / GenServer.call | 852 | 113 | 170 | 592 | 41.1 | 56.0 | 1.4 | 2.8 | 3.0 | 72.3 | 114 | `gen_via_self` (equivalent) | as 7a; the self-send is a static call inside the class module |
| 7g | actor method reading two getters of a typed sealed Value / GenServer.call | 778 | 94.1 | 141 | 591 | 37.0 | 56.0 | 1.3 | 2.5 | 2.5 | 57.0 | 85.0 | `gen_sum_of` (equivalent) | as 7a; each `p x` is a tag + __is_slot/1-guarded maps:get with no cell bracket, the `+` a guarded BIF with none either (BT-4279) |
| 8a | on: Error do: without a raise / try-rescue | 8.67 | 3.00 | 0.00 | 1.53 | 0.00 | 0.00 | 5.7 | - | - | 3.00 | 0.00 | `try_no_raise` (equivalent) | `Error` class ref built per entry (whereis_class + module_name gen_server:call), class_vars snapshot, try |
| 8b | on: Error do: with a raise / raise-rescue | 1060 | 105 | 830 | 46.6 | 13.2 | 36.0 | 22.8 | 7.9 | 23.1 | 91.5 | 794 | `try_raise` (equivalent) | as 8a + `Error signal:` raised in the caller behind its caller-safe raise key (one persistent_term read, BT-4270), wrapped and class-matched; frames built only on read |
| 9a | (Result ok: x) value / {:ok, x} match | 29.4 | 14.1 | 12.0 | 3.02 | 2.02 | 3.00 | 9.7 | 7.0 | 4.0 | 12.1 | 9.00 | `ok_match` (equivalent) | class_send(Result, 'ok:') gen_server:call; `value` as a block-or-send case |
| 9b | r isOk / match?({:ok, _}, r) | 4.91 | 3.00 | 0.00 | 0.12 | 0.00 | 0.00 | - | - | - | 3.00 | 0.00 | `ok_is_ok` (equivalent) | tag-guarded direct Result:dispatch/3 (BT-4069); mismatch falls back to send/3 |
| 10a | Dictionary at:put: / Map.put | 11.5 | 4.01 | 10.0 | 6.67 | 1.01 | 6.00 | 1.7 | 4.0 | 1.7 | 3.00 | 4.00 | `map_put` (equivalent) | send(D, 'at:put:', ...) -> Dictionary:dispatch/3 -> maps:put |
| 10b | Dictionary at: / Map.get | 5.90 | 3.00 | 0.00 | 2.20 | 3.00 | 0.00 | 2.7 | 1.0 | - | 0.00 | 0.00 | `map_get` (equivalent) | send(D, 'at:', ...) -> Dictionary:dispatch/3 -> maps:get |
| 10c | List add: (100 elements) / l ++ [x] | 143 | 7.74 | 202 | 142 | 4.73 | 200 | 1.0 | 1.6 | 1.0 | 3.01 | 2.00 | `list_append` (equivalent) | send(L, 'add:', [7]) -> List primitive (++) |
| 10d | List includes: (100 elements) / Enum.member? | 31.2 | 9.00 | 0.00 | 32.1 | 8.00 | 0.00 | 1.0 | 1.1 | - | 1.00 | 0.00 | `list_member` (equivalent) | send(L, 'includes:', [50]) -> List primitive (lists:member) |
| 10e | String ++ / <> | 50.3 | 4.06 | 11.0 | 44.2 | 0.05 | 8.00 | 1.1 | - | 1.4 | 4.02 | 3.00 | `binary_concat` (equivalent) | is_list guard, iolist_to_binary([binary_to_list(S), binary_to_list("!")]) |
| 11a | 1 to: 100 do: summing / recursive sum | 104 | 102 | 7.00 | 54.8 | 102 | 0.00 | 1.9 | 1.0 | - | 0.05 | 7.00 | `sum_recursive` (equivalent) | letrec loop; + with is_number guard and coercion try |
| 11q | (1 to: 100) do: summing / recursive sum | 891 | 413 | 255 | 59.8 | 102 | 0.00 | 14.9 | 4.1 | - | 311 | 255 | `sum_recursive` (equivalent) | letrec loop over the Interval's integer bounds (BT-6595; was to: -> Interval, to_list, foldl closure) |
| 11r | [i <= 100] whileTrue: summing / recursive sum | 225 | 304 | 8.00 | 55.2 | 102 | 0.00 | 4.1 | 3.0 | - | 202 | 8.00 | `sum_recursive` (equivalent) | letrec loop, sum and i threaded as loop arguments |
| 11b | a + 1, a :: Integer / a + 1 | 0.08 | 0.00 | 0.00 | 0.15 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | `add` (equivalent) | erlang:'+'(A, 1) |
| 11c | a + 1, a untyped / a + 1 | 1.31 | 0.00 | 0.00 | 0.08 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | `add` (equivalent) | is_number guard, erlang:'+' |
| 11d | a > 0 ifTrue: [1] ifFalse: [2] / if | 1.40 | 0.00 | 0.00 | 0.23 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | `if_else` (equivalent) | send(Bool, 'ifTrue:ifFalse:', [fun, fun]) -> True:dispatch/3 |
| 11e | a < 10, a :: Integer / a < 10 | 1.25 | 0.00 | 0.00 | 0.20 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | `less` (equivalent) | is_number guard (declared Integer, BT-4823), erlang:'<' |
| 11f | [a > i] whileTrue:, a :: Integer / recursion | 14.3 | 19.1 | 7.00 | 4.61 | 7.00 | 0.00 | 3.1 | 2.7 | - | 12.1 | 7.00 | `while_to` (equivalent) | letrec loop; is_number guard on the typed limit (BT-4823), its number arm an is_number(I) test (ADR 0116 addendum, BT-5210), erlang:'>'; else send_number_comparison/4 |
| 11g | a max: 3, a :: Integer / max(a, 3) | 3.79 | 4.00 | 0.00 | 0.12 | 0.00 | 0.00 | - | - | - | 4.00 | 0.00 | `max_of` (equivalent) | Number>>max: (self guarded: Number is not a proven class; the declared other is tested, BT-5210), erlang:'>' |
| 11h | 5 < b, b untyped / 5 < b | 1.22 | 0.00 | 0.00 | 0.30 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | `lit_less` (equivalent) | case is_number(B): erlang:'<'(5, B); else send_number_comparison(B, 'lessThanFromNumber:', [5], '<') (ADR 0116 addendum, BT-5210; the call arm gives the site a frame) |
| 11i | a < b, both untyped / a < b | 1.38 | 0.00 | 0.00 | 0.19 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | `less_ab` (equivalent) | is_number(A) -> is_number(B) ? erlang:'<'(A, B) : send_number_comparison/4; else send(A, '<', [B]) (BT-5210; no is_binary arm since BT-5261) |
| 11j | a < b, a :: Integer, b untyped / a < b | 1.32 | 0.00 | 0.00 | 0.33 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | `less_ab` (equivalent) | as 11e, with B untyped: is_number guard on the declared-Integer A, its true arm is_number(B) ? erlang:'<'(A, B) : send_number_comparison/4 (BT-5210) |
| 11k | 5 + b, b untyped / 5 + b | 1.23 | 0.00 | 0.00 | 0.18 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | `lit_add` (equivalent) | erlang:'+'(5, B) in a try; on badarith an is_number(B) test then send_number_coercion/4 (the arithmetic reference the comparison addendum matches) |
| 11m | "m" < b, b untyped / "m" < b | 8.46 | 0.00 | 0.00 | 6.39 | 0.00 | 0.00 | 1.3 | - | - | 0.00 | 0.00 | `lit_str_less` (equivalent) | case is_record(B, beamtalk_string, 2): erlang:'<'("m", B); else erlang:error({beamtalk_ordering_type_error, "m", '<', B}) (BT-5213; frame-free) |
| 11n | a < b, both untyped Strings / a < b | 13.4 | 10.0 | 2.00 | 0.45 | 0.00 | 0.00 | - | - | - | 10.0 | 2.00 | `less_ab` (equivalent) | is_number(A) false for a tagged String: send(A, '<', [B]) -> String>>< body: is_record(B, beamtalk_string, 2) ? erlang:'<' : erlang:error({beamtalk_ordering_type_error, ...}) (BT-5213) |
| 11p | a < b, a :: String, b :: String / a < b | 1.26 | 0.00 | 0.00 | 0.53 | 0.00 | 0.00 | 2.4 | - | - | 0.00 | 0.00 | `less_ab` (equivalent) | is_record(A, beamtalk_string, 2) -> is_record(B, beamtalk_string, 2) ? erlang:'<'(A, B) : erlang:error({beamtalk_ordering_type_error, ...}); else send(A, '<', [B]) (BT-5261; inline, was a dispatch to String>><) |
| 11o | #m < b, b untyped / :m < b | 12.3 | 7.02 | 2.00 | 1.77 | 0.00 | 0.00 | 7.0 | - | - | 7.02 | 2.00 | `lit_sym_less` (equivalent) | send(A, '<', [B]) -> Symbol>>< body: is_atom(B) and not nil/true/false ? erlang:'<' : erlang:error({beamtalk_ordering_type_error, ...}) (BT-5213) |
| 11l | actor method [0 < self.n] whileTrue: writing a field / GenServer.call | 897 | 96.5 | 203 | 620 | 45.1 | 80.0 | 1.4 | 2.1 | 2.5 | 51.4 | 123 | `gen_spin` (equivalent) | as 7a; in the actor (cell mode, ADR 0156) the loop is a plain letrec whose condition and body are plain expressions in the loop function (`let _CondVal = <cond> in case _CondVal of ...`, `let _ = <body> in apply Loop ()`, BT-6136; no per-iteration fun), lowered in place, so each self.count access uses the inline cell form (erlang:get/put on '$bt_actor_state', maps:get/put on the cell's map) with no take() capture and no beamtalk_actor_state get/put per iteration (BT-6094); the condition 0 < self.count keeps the BT-4279 fast path is_number(Count) -> erlang:'<', else send_number_comparison/4 |
| 12a | p class / p.__struct__ | 10.0 | 1.04 | 4.00 | 1.41 | 0.00 | 0.00 | 7.1 | - | - | 1.04 | 4.00 | `struct_of` (equivalent) | typed receiver (BT-4127): is_map + tag guard, erlang:whereis + class-object tuple with the pinned module; untyped: beamtalk_primitive:class_of_object derived-cache hit |
| 12b | p isKindOf: VbPoint / is_struct(p, Point) | 74.5 | 14.1 | 15.0 | 0.83 | 0.00 | 0.00 | 90.2 | - | - | 14.1 | 15.0 | `is_struct_check` (equivalent) | class ref built per call (whereis_class + module_name_safe) + send(P, 'isKindOf:') -> direct objectIsKindOf/2 call (no FFI proxy, BT-4410): one memoised {is_kind_of, C, B} lookup (BT-4221) |
| 12c | s isKindOf: String / is_binary(s) | 27.4 | 2.00 | 0.00 | 1.18 | 0.00 | 0.00 | 23.3 | - | - | 2.00 | 0.00 | `is_binary_check` (equivalent) | as 12b, but the String literal bakes its module (whereis only, no module_name_safe, BT-4411) and String:dispatch/3 takes the memoised inherited_target verdict {value, Object, ...} straight to Object:dispatch/3 (BT-4260; no per-level extensions walk) |
| 13a | FFI call, integer result / direct call | 5.33 | 1.00 | 0.00 | 4.83 | 1.00 | 0.00 | 1.1 | 1.0 | - | 0.00 | 0.00 | `direct_phash2` (equivalent) | direct erlang:phash2(A) in a try (BT-4485), behind an is_number/is_atom/is_pid argument guard: the spec proves the Integer result needs no coercion; errors go to ffi_call_raised/8 |
| 13b | FFI call, binary result, caller-typed / direct call | 7.81 | 1.01 | 3.00 | 7.75 | 1.01 | 3.00 | 1.0 | 1.0 | 1.0 | -0.01 | 0.00 | `direct_integer_to_binary` (equivalent) | direct erlang:integer_to_binary(A) in a try (BT-4755), behind an is_number/is_atom/is_pid argument guard: the spec's binary() result (String \| Binary) needs no coercion; errors go to ffi_call_raised/8 |
| 13e | FFI call, binary argument, integer result / direct call | 10.2 | 1.00 | 0.00 | 9.12 | 1.00 | 0.00 | 1.1 | 1.0 | - | 0.00 | 0.00 | `direct_phash2` (equivalent) | direct erlang:phash2(S) in a try (BT-4759), behind an is_number/is_atom/is_pid/is_binary argument guard: the raw Binary argument passes is_binary and needs no unwrap_string_args (a tagged String literal would fail the guard and take the direct_call/4 fallback); errors go to ffi_call_raised/8 |
| 13c | FFI call, {ok, V} result / direct call | 10.8 | 4.10 | 10.0 | 4.56 | 1.01 | 3.00 | 2.4 | 4.0 | 3.3 | 3.09 | 7.00 | `direct_maps_find` (equivalent) | direct maps:find(K, D) in a try (BT-4770), behind an is_number/is_atom/is_pid argument guard (plus is_map for the Dictionary D): the {ok, V} result is wrapped to Result inline (beamtalk_result:from_tagged_tuple/1, ADR 0076); errors go to ffi_call_raised/8 |
| 13d | FFI call, ok-atom result / apply | 6.20 | 5.06 | 7.00 | 1.69 | 2.00 | 0.00 | 3.7 | 2.5 | - | 3.06 | 7.00 | `apply_ffi_ok` (equivalent) | direct vs_ffi:ffi_ok() in a try (BT-4770): the package's own native/ spec proves the bare ok, wrapped to Result inline; errors go to ffi_call_raised/8 |
| 14a | typed Tuple at: / elem(t, 0) | 4.33 | 3.00 | 0.00 | 0.21 | 0.00 | 0.00 | - | - | - | 3.00 | 0.00 | `tuple_elem` (equivalent) | is_tuple-guarded direct Tuple:dispatch/3 (BT-4294); 'at:' reads an in-range element inline (BT-4400) |
| 14b | class reference: last := VbPoint / Point | 9.45 | 1.00 | 0.00 | -0.15 | 0.00 | 0.00 | - | - | - | 1.00 | 0.00 | `module_ref` (equivalent) | class reference per use: whereis of the compile-time registered name + module_name_safe (BT-4295) |
| 15a | DynamicSupervisor startChild + terminateChild / start_child + terminate_child | 5315 | 358 | 464 | 3169 | 277 | 317 | 1.7 | 1.3 | 1.5 | 81.4 | 147 | `pool_start_terminate` (equivalent) | DynamicSupervisor:startChild -> beamtalk_supervisor:startChild (pool class + maxChildren read from the supervisor dictionary, supervisor:start_child, SupervisionChildAdded/ActorSpawned announcements skipped when no system-bus subscription can match (no matching subscriber)) + terminateChild |
| 15b | capped (maxChildren: 8) DynamicSupervisor startChild + terminateChild / max_children: 8 | 7599 | 427 | 597 | 3172 | 277 | 317 | 2.4 | 1.5 | 1.9 | 150 | 280 | `pool_start_terminate` (equivalent) | as 15a, with the atomic maxChildren cap: capacity token, monitor and slot release per child |
| 16a | async actor start: spawnMonitoredAsync + continueWith: #run + stopWith: + DOWN / GenServer async start + handle_continue + stop | 2738 | 41.2 | 42.0 | 782 | 20.0 | 21.0 | 3.5 | 2.1 | 2.0 | 21.2 | 21.0 | `gen_async_run` (equivalent) | VbRunner spawnMonitoredAsync -> beamtalk_actor_ffi:doSpawnMonitoredAsync (spawn_opt monitor, enter_loop, initialize, handle_continue #run, stopWith:); the caller waits for the DOWN (BT-4845) |
| 16b | as 16a, spawnMonitoredAsyncWith: / GenServer async start + handle_continue + stop | 2760 | 41.2 | 42.0 | 789 | 20.0 | 21.0 | 3.5 | 2.1 | 2.0 | 21.2 | 21.0 | `gen_async_run` (equivalent) | as 16a through spawnMonitoredAsyncWith: |
| 16c | plain Actor spawn + stop / GenServer.start + stop | 3415 | 97.2 | 144 | 1681 | 73.2 | 83.0 | 2.0 | 1.3 | 1.7 | 24.1 | 60.9 | `gen_start_stop` (equivalent) | VbCounter spawn (synchronous start, init ack) + stop |
| 16d | 100 async actor starts in flight, then all DOWNs / 100 GenServer async starts | 211592 | 4048 | 4486 | 87523 | 2942 | 2300 | 2.4 | 1.4 | 2.0 | 1106 | 2186 | `gen_async_run_batch` (equivalent) | as 16a, but 100 actors are started before any DOWN is awaited (one operation is the batch) |

## Elixir alternates (net ns / red / words)

| Row | Elixir | Kind | ns | red | words |
|---|---|---|--:|--:|--:|
| 0 | `baseline` | floor | 0.00 | 0.00 | 0.00 |
| 0b | `baseline` | floor | -0.09 | 0.00 | 0.00 |
| 1a | `getter_dot` | equivalent | 1.48 | 0.00 | 0.00 |
| 1a | `getter_fun` | equivalent | 1.89 | 2.00 | 0.00 |
| 1a | `getter_match` | equivalent | 1.07 | 0.00 | 0.00 |
| 1b | `getter_dot` | equivalent | 1.52 | 0.00 | 0.00 |
| 1c | `point_sum` | equivalent | 1.83 | 2.00 | 0.00 |
| 2a | `with_x` | equivalent | 32.4 | 0.00 | 6.00 |
| 2b | `construct` | equivalent | 2.90 | 0.05 | 6.00 |
| 2c | `construct_map` | equivalent | 32.3 | 26.0 | 36.0 |
| 2c | `construct` | equivalent | 2.60 | 0.05 | 6.00 |
| 2d | `mapset_new` | equivalent | -0.04 | 0.00 | 0.00 |
| 2e | `construct` | equivalent | 2.59 | 0.05 | 6.00 |
| 3a | `remote_call` | equivalent | 1.56 | 2.00 | 0.00 |
| 3b | `remote_call` | equivalent | 1.48 | 2.00 | 0.00 |
| 3c | `remote_call` | equivalent | 1.48 | 2.00 | 0.00 |
| 3d | `dyn_remote_call` | equivalent | 6.34 | 2.00 | 0.00 |
| 3d | `remote_call` | equivalent | 1.70 | 2.00 | 0.00 |
| 3e | `remote_call` | equivalent | 1.37 | 2.00 | 0.00 |
| 3k | `remote_const_int` | equivalent | 1.58 | 2.00 | 0.00 |
| 3k | `module_attr_int` | equivalent | -0.03 | 0.00 | 0.00 |
| 3l | `remote_const_string` | equivalent | 1.58 | 2.00 | 0.00 |
| 3l | `module_attr_string` | equivalent | 0.02 | 0.00 | 0.00 |
| 3m | `remote_const_atom` | equivalent | 1.40 | 2.00 | 0.00 |
| 3m | `module_attr_atom` | equivalent | -0.05 | 0.00 | 0.00 |
| 4a | `getter_dot` | equivalent | 1.61 | 0.00 | 0.00 |
| 4b | `protocol` | equivalent | 8.82 | 7.00 | 0.00 |
| 4b | `apply3` | equivalent | 6.42 | 2.00 | 0.00 |
| 4b | `dyn_module` | equivalent | 6.38 | 2.00 | 0.00 |
| 4c | `square_area` | equivalent | 1.81 | 2.00 | 0.00 |
| 4c | `protocol` | equivalent | 9.00 | 7.00 | 0.00 |
| 5a | `delegate` | equivalent | 2.11 | 3.00 | 0.00 |
| 5b | `delegate_via_self` | equivalent | 2.33 | 4.00 | 0.00 |
| 5c | `has_key` | equivalent | 3.17 | 0.00 | 0.00 |
| 6a | `fun_call` | equivalent | 1.56 | 2.00 | 0.00 |
| 6b | `enum_reduce_sum` | equivalent | 252 | 303 | 0.00 |
| 6b | `lists_foldl` | equivalent | 267 | 302 | 0.00 |
| 6c | `enum_each` | equivalent | 315 | 303 | 0.00 |
| 6d | `enum_map` | equivalent | 788 | 404 | 200 |
| 6e | `enum_reduce_sum` | equivalent | 299 | 303 | 0.00 |
| 6e | `lists_foldl` | equivalent | 242 | 302 | 0.00 |
| 6f | `enum_map_counting` | equivalent | 1141 | 414 | 803 |
| 6g | `enum_filter_counting` | equivalent | 552 | 315 | 500 |
| 6h | `map_collect_counting` | equivalent | 4487 | 1165 | 3714 |
| 7a | `gen_call` | equivalent | 584 | 37.0 | 56.0 |
| 7b | `gen_update` | equivalent | 586 | 37.0 | 56.0 |
| 7c | `gen_cast` | equivalent | 91.8 | 18.2 | 12.0 |
| 7d | `gen_probe` | equivalent | 583 | 37.0 | 56.0 |
| 7e | `gen_via_self` | equivalent | 593 | 42.0 | 56.0 |
| 7f | `gen_via_self` | equivalent | 592 | 41.1 | 56.0 |
| 7g | `gen_sum_of` | equivalent | 591 | 37.0 | 56.0 |
| 8a | `try_no_raise` | equivalent | 1.53 | 0.00 | 0.00 |
| 8b | `try_raise` | equivalent | 46.6 | 13.2 | 36.0 |
| 9a | `ok_match` | equivalent | 3.02 | 2.02 | 3.00 |
| 9b | `ok_is_ok` | equivalent | 0.12 | 0.00 | 0.00 |
| 10a | `map_put` | equivalent | 6.67 | 1.01 | 6.00 |
| 10b | `map_get` | equivalent | 2.20 | 3.00 | 0.00 |
| 10c | `list_append` | equivalent | 142 | 4.73 | 200 |
| 10d | `list_member` | equivalent | 32.1 | 8.00 | 0.00 |
| 10e | `binary_concat` | equivalent | 44.2 | 0.05 | 8.00 |
| 11a | `sum_recursive` | equivalent | 54.8 | 102 | 0.00 |
| 11a | `sum_reduce_range` | equivalent | 180 | 252 | 0.00 |
| 11q | `sum_recursive` | equivalent | 59.8 | 102 | 0.00 |
| 11q | `sum_reduce_range` | equivalent | 182 | 252 | 0.00 |
| 11r | `sum_recursive` | equivalent | 55.2 | 102 | 0.00 |
| 11r | `sum_reduce_range` | equivalent | 188 | 252 | 0.00 |
| 11b | `add` | equivalent | 0.15 | 0.00 | 0.00 |
| 11c | `add` | equivalent | 0.08 | 0.00 | 0.00 |
| 11d | `if_else` | equivalent | 0.23 | 0.00 | 0.00 |
| 11e | `less` | equivalent | 0.20 | 0.00 | 0.00 |
| 11f | `while_to` | equivalent | 4.61 | 7.00 | 0.00 |
| 11g | `max_of` | equivalent | 0.12 | 0.00 | 0.00 |
| 11h | `lit_less` | equivalent | 0.30 | 0.00 | 0.00 |
| 11i | `less_ab` | equivalent | 0.19 | 0.00 | 0.00 |
| 11j | `less_ab` | equivalent | 0.33 | 0.00 | 0.00 |
| 11k | `lit_add` | equivalent | 0.18 | 0.00 | 0.00 |
| 11m | `lit_str_less` | equivalent | 6.39 | 0.00 | 0.00 |
| 11n | `less_ab` | equivalent | 0.45 | 0.00 | 0.00 |
| 11p | `less_ab` | equivalent | 0.53 | 0.00 | 0.00 |
| 11o | `lit_sym_less` | equivalent | 1.77 | 0.00 | 0.00 |
| 11l | `gen_spin` | equivalent | 620 | 45.1 | 80.0 |
| 12a | `struct_of` | equivalent | 1.41 | 0.00 | 0.00 |
| 12b | `is_struct_check` | equivalent | 0.83 | 0.00 | 0.00 |
| 12c | `is_binary_check` | equivalent | 1.18 | 0.00 | 0.00 |
| 13a | `direct_phash2` | equivalent | 4.83 | 1.00 | 0.00 |
| 13a | `apply_phash2` | equivalent | 4.82 | 1.00 | 0.00 |
| 13b | `direct_integer_to_binary` | equivalent | 7.75 | 1.01 | 3.00 |
| 13b | `apply_integer_to_binary` | equivalent | 7.92 | 1.01 | 3.00 |
| 13e | `direct_phash2` | equivalent | 9.12 | 1.00 | 0.00 |
| 13e | `apply_phash2` | equivalent | 9.10 | 1.00 | 0.00 |
| 13c | `direct_maps_find` | equivalent | 4.56 | 1.01 | 3.00 |
| 13c | `apply_maps_find` | equivalent | 4.91 | 1.01 | 3.00 |
| 13d | `apply_ffi_ok` | equivalent | 1.69 | 2.00 | 0.00 |
| 14a | `tuple_elem` | equivalent | 0.21 | 0.00 | 0.00 |
| 14b | `module_ref` | equivalent | -0.15 | 0.00 | 0.00 |
| 15a | `pool_start_terminate` | equivalent | 3169 | 277 | 317 |
| 15b | `pool_start_terminate` | equivalent | 3172 | 277 | 317 |
| 16a | `gen_async_run` | equivalent | 782 | 20.0 | 21.0 |
| 16a | `gen_start_monitor_run` | equivalent | 969 | 35.3 | 55.0 |
| 16a | `spawn_monitor_exit` | floor | 529 | 10.0 | 17.0 |
| 16b | `gen_async_run` | equivalent | 789 | 20.0 | 21.0 |
| 16b | `gen_start_monitor_run` | equivalent | 965 | 35.3 | 55.0 |
| 16b | `spawn_monitor_exit` | floor | 534 | 10.0 | 17.0 |
| 16c | `gen_start_stop` | equivalent | 1681 | 73.2 | 83.0 |
| 16d | `gen_async_run_batch` | equivalent | 87523 | 2942 | 2300 |
| 16d | `spawn_monitor_batch` | floor | 69035 | 2021 | 1900 |

## Raw (not net): baseline and caller-only share

| Row | Side | Fun | ns | red | words | caller red | caller words |
|---|---|---|--:|--:|--:|--:|--:|
| 0 | bt | baseline: | 0.89 | 1.00 | 0.00 | 1.00 | 0.00 |
| 0 | ex | baseline | 0.90 | 1.00 | 0.00 | 1.00 | 0.00 |
| 0b | bt | loopNoAssign: | 3.58 | 4.02 | 2.00 | 4.02 | 2.00 |
| 0b | ex | baseline | 0.81 | 1.00 | 0.00 | 1.00 | 0.00 |
| 1a | bt | getterSealed:p: | 4.64 | 4.00 | 0.00 | 4.00 | 0.00 |
| 1a | ex | getter_dot | 2.38 | 1.00 | 0.00 | 1.00 | 0.00 |
| 1a | ex | getter_fun | 2.78 | 3.00 | 0.00 | 3.00 | 0.00 |
| 1a | ex | getter_match | 1.97 | 1.00 | 0.00 | 1.00 | 0.00 |
| 1b | bt | getterOpen:p: | 4.77 | 4.00 | 0.00 | 4.00 | 0.00 |
| 1b | ex | getter_dot | 2.42 | 1.00 | 0.00 | 1.00 | 0.00 |
| 1c | bt | sumSealed:p: | 5.85 | 4.00 | 0.00 | 4.00 | 0.00 |
| 1c | ex | point_sum | 2.72 | 3.00 | 0.00 | 3.00 | 0.00 |
| 2a | bt | withX:p: | 9.34 | 5.01 | 6.00 | 5.01 | 6.00 |
| 2a | ex | with_x | 33.3 | 1.00 | 6.00 | 1.00 | 6.00 |
| 2b | bt | construct:a: | 14.8 | 4.06 | 6.00 | 4.06 | 6.00 |
| 2b | ex | construct | 3.80 | 1.05 | 6.00 | 1.05 | 6.00 |
| 2c | bt | constructMap:a: | 139 | 52.3 | 49.0 | 52.3 | 49.0 |
| 2c | ex | construct | 3.50 | 1.05 | 6.00 | 1.05 | 6.00 |
| 2c | ex | construct_map | 33.2 | 27.0 | 36.0 | 27.0 | 36.0 |
| 2d | bt | constructBag: | 16.3 | 7.00 | 0.00 | 7.00 | 0.00 |
| 2d | ex | mapset_new | 0.86 | 1.00 | 0.00 | 1.00 | 0.00 |
| 2e | bt | constructLeaf:a: | 83.7 | 15.3 | 29.0 | 15.3 | 29.0 |
| 2e | ex | construct | 3.49 | 1.05 | 6.00 | 1.05 | 6.00 |
| 3a | bt | classSealedMethod: | 10.0 | 4.00 | 0.00 | 4.00 | 0.00 |
| 3a | ex | remote_call | 2.46 | 3.00 | 0.00 | 3.00 | 0.00 |
| 3b | bt | sealedClassMethod: | 10.8 | 4.00 | 0.00 | 4.00 | 0.00 |
| 3b | ex | remote_call | 2.38 | 3.00 | 0.00 | 3.00 | 0.00 |
| 3c | bt | openClassMethod: | 13.5 | 4.00 | 0.00 | 4.00 | 0.00 |
| 3c | ex | remote_call | 2.38 | 3.00 | 0.00 | 3.00 | 0.00 |
| 3d | bt | dynClassMethod:c: | 80.2 | 28.0 | 37.0 | 28.0 | 37.0 |
| 3d | ex | dyn_remote_call | 7.23 | 3.00 | 0.00 | 3.00 | 0.00 |
| 3d | ex | remote_call | 2.59 | 3.00 | 0.00 | 3.00 | 0.00 |
| 3e | bt | inheritedClassMethod: | 92.4 | 26.2 | 34.0 | 26.2 | 34.0 |
| 3e | ex | remote_call | 2.26 | 3.00 | 0.00 | 3.00 | 0.00 |
| 3k | bt | intConstant: | 13.1 | 2.00 | 0.00 | 2.00 | 0.00 |
| 3k | ex | module_attr_int | 0.86 | 1.00 | 0.00 | 1.00 | 0.00 |
| 3k | ex | remote_const_int | 2.48 | 3.00 | 0.00 | 3.00 | 0.00 |
| 3l | bt | stringConstant: | 27.1 | 2.00 | 0.00 | 2.00 | 0.00 |
| 3l | ex | module_attr_string | 0.92 | 1.00 | 0.00 | 1.00 | 0.00 |
| 3l | ex | remote_const_string | 2.48 | 3.00 | 0.00 | 3.00 | 0.00 |
| 3m | bt | symbolConstant: | 16.2 | 2.00 | 0.00 | 2.00 | 0.00 |
| 3m | ex | module_attr_atom | 0.85 | 1.00 | 0.00 | 1.00 | 0.00 |
| 3m | ex | remote_const_atom | 2.29 | 3.00 | 0.00 | 3.00 | 0.00 |
| 4a | bt | dynGetter:o: | 36.0 | 7.04 | 4.00 | 7.04 | 4.00 |
| 4a | ex | getter_dot | 2.51 | 1.00 | 0.00 | 1.00 | 0.00 |
| 4b | bt | dynArea:o: | 36.6 | 7.04 | 4.00 | 7.04 | 4.00 |
| 4b | ex | apply3 | 7.32 | 3.00 | 0.00 | 3.00 | 0.00 |
| 4b | ex | dyn_module | 7.27 | 3.00 | 0.00 | 3.00 | 0.00 |
| 4b | ex | protocol | 9.72 | 8.00 | 0.00 | 8.00 | 0.00 |
| 4c | bt | typedArea:s: | 4.64 | 4.00 | 0.00 | 4.00 | 0.00 |
| 4c | ex | protocol | 9.90 | 8.00 | 0.00 | 8.00 | 0.00 |
| 4c | ex | square_area | 2.71 | 3.00 | 0.00 | 3.00 | 0.00 |
| 5a | bt | inherited:s: | 5.14 | 5.00 | 0.00 | 5.00 | 0.00 |
| 5a | ex | delegate | 3.00 | 4.00 | 0.00 | 4.00 | 0.00 |
| 5b | bt | inheritedViaSelf:s: | 6.48 | 7.00 | 0.00 | 7.00 | 0.00 |
| 5b | ex | delegate_via_self | 3.22 | 5.00 | 0.00 | 5.00 | 0.00 |
| 5c | bt | hasField:s: | 39.9 | 7.03 | 4.00 | 7.03 | 4.00 |
| 5c | ex | has_key | 4.07 | 1.00 | 0.00 | 1.00 | 0.00 |
| 6a | bt | blockValue:blk: | 2.47 | 3.00 | 0.00 | 3.00 | 0.00 |
| 6a | ex | fun_call | 2.46 | 3.00 | 0.00 | 3.00 | 0.00 |
| 6b | bt | doSum:list: | 201 | 303 | 0.00 | 303 | 0.00 |
| 6b | ex | enum_reduce_sum | 253 | 304 | 0.00 | 304 | 0.00 |
| 6b | ex | lists_foldl | 268 | 303 | 0.00 | 303 | 0.00 |
| 6c | bt | doNoAssign:list: | 329 | 304 | 0.00 | 304 | 0.00 |
| 6c | ex | enum_each | 316 | 304 | 0.00 | 304 | 0.00 |
| 6d | bt | collect:list: | 591 | 404 | 200 | 404 | 200 |
| 6d | ex | enum_map | 788 | 405 | 200 | 405 | 200 |
| 6e | bt | inject:list: | 203 | 303 | 0.00 | 303 | 0.00 |
| 6e | ex | enum_reduce_sum | 300 | 304 | 0.00 | 304 | 0.00 |
| 6e | ex | lists_foldl | 243 | 303 | 0.00 | 303 | 0.00 |
| 6f | bt | collectWriting:list: | 553 | 317 | 703 | 317 | 703 |
| 6f | ex | enum_map_counting | 1142 | 415 | 803 | 415 | 803 |
| 6g | bt | selectWriting:list: | 547 | 316 | 503 | 316 | 503 |
| 6g | ex | enum_filter_counting | 553 | 316 | 500 | 316 | 500 |
| 6h | bt | dictCollectWriting:d: | 9158 | 2797 | 4506 | 2797 | 4506 |
| 6h | ex | map_collect_counting | 4488 | 1166 | 3714 | 1166 | 3714 |
| 7a | bt | actorCall:c: | 763 | 89.0 | 131 | 34.0 | 62.0 |
| 7a | ex | gen_call | 585 | 38.0 | 56.0 | 17.0 | 33.0 |
| 7b | bt | actorUpdate:c: | 796 | 92.0 | 143 | 34.0 | 62.0 |
| 7b | ex | gen_update | 587 | 38.0 | 56.0 | 17.0 | 33.0 |
| 7c | bt | actorCast:c: | 221 | 67.8 | 64.0 | 24.1 | 17.0 |
| 7c | ex | gen_cast | 92.7 | 19.2 | 12.0 | 7.02 | 3.00 |
| 7d | bt | actorProbe:c: | 760 | 95.0 | 134 | 34.0 | 62.0 |
| 7d | ex | gen_probe | 584 | 38.0 | 56.0 | 17.0 | 33.0 |
| 7e | bt | actorViaSelfSub:c: | 957 | 146 | 194 | 34.0 | 62.0 |
| 7e | ex | gen_via_self | 594 | 43.0 | 56.0 | 17.0 | 33.0 |
| 7f | bt | actorViaSelf:c: | 853 | 114 | 170 | 34.0 | 62.0 |
| 7f | ex | gen_via_self | 593 | 42.1 | 56.0 | 17.0 | 33.0 |
| 7g | bt | actorSumOf:c: | 778 | 95.1 | 141 | 34.0 | 64.0 |
| 7g | ex | gen_sum_of | 592 | 38.0 | 56.0 | 17.0 | 33.0 |
| 8a | bt | onDoNoRaise: | 9.56 | 4.00 | 0.00 | 4.00 | 0.00 |
| 8a | ex | try_no_raise | 2.43 | 1.00 | 0.00 | 1.00 | 0.00 |
| 8b | bt | onDoRaise: | 1061 | 106 | 830 | 106 | 830 |
| 8b | ex | try_raise | 47.5 | 14.2 | 36.0 | 14.2 | 36.0 |
| 9a | bt | resultOk: | 30.3 | 15.1 | 12.0 | 15.1 | 12.0 |
| 9a | ex | ok_match | 3.91 | 3.02 | 3.00 | 3.02 | 3.00 |
| 9b | bt | resultIsOk:r: | 5.80 | 4.00 | 0.00 | 4.00 | 0.00 |
| 9b | ex | ok_is_ok | 1.02 | 1.00 | 0.00 | 1.00 | 0.00 |
| 10a | bt | dictPut:d: | 12.4 | 5.01 | 10.0 | 5.01 | 10.0 |
| 10a | ex | map_put | 7.57 | 2.01 | 6.00 | 2.01 | 6.00 |
| 10b | bt | dictAt:d: | 6.79 | 4.00 | 0.00 | 4.00 | 0.00 |
| 10b | ex | map_get | 3.10 | 4.00 | 0.00 | 4.00 | 0.00 |
| 10c | bt | listAdd:list: | 144 | 8.74 | 202 | 8.74 | 202 |
| 10c | ex | list_append | 142 | 5.73 | 200 | 5.73 | 200 |
| 10d | bt | listIncludes:list: | 32.1 | 10.0 | 0.00 | 10.0 | 0.00 |
| 10d | ex | list_member | 33.0 | 9.00 | 0.00 | 9.00 | 0.00 |
| 10e | bt | stringConcat:s: | 51.2 | 5.06 | 11.0 | 5.06 | 11.0 |
| 10e | ex | binary_concat | 45.1 | 1.05 | 8.00 | 1.05 | 8.00 |
| 11a | bt | sumToDo: | 105 | 103 | 7.00 | 103 | 7.00 |
| 11a | ex | sum_recursive | 55.7 | 103 | 0.00 | 103 | 0.00 |
| 11a | ex | sum_reduce_range | 181 | 253 | 0.00 | 253 | 0.00 |
| 11b | bt | add:a: | 0.97 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11b | ex | add | 1.05 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11c | bt | addUntyped:a: | 2.20 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11c | ex | add | 0.98 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11d | bt | ifTrueIfFalse:a: | 2.29 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11d | ex | if_else | 1.12 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11e | bt | lessTyped:a: | 2.14 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11e | ex | less | 1.10 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11f | bt | whileTyped:a: | 15.2 | 20.1 | 7.00 | 20.1 | 7.00 |
| 11f | ex | while_to | 5.51 | 8.00 | 0.00 | 8.00 | 0.00 |
| 11g | bt | maxTyped:a: | 4.68 | 5.00 | 0.00 | 5.00 | 0.00 |
| 11g | ex | max_of | 1.02 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11h | bt | litLess:b: | 2.11 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11h | ex | lit_less | 1.20 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11i | bt | untypedLess:a:b: | 2.27 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11i | ex | less_ab | 1.09 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11j | bt | typedLess:a:b: | 2.21 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11j | ex | less_ab | 1.23 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11k | bt | litAdd:b: | 2.12 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11k | ex | lit_add | 1.07 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11l | bt | actorSpin:c: | 898 | 97.5 | 203 | 34.0 | 62.0 |
| 11l | ex | gen_spin | 621 | 46.1 | 80.0 | 17.0 | 33.0 |
| 11m | bt | litStrLess:b: | 9.35 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11m | ex | lit_str_less | 7.29 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11n | bt | untypedStrLess:a:b: | 14.3 | 11.0 | 2.00 | 11.0 | 2.00 |
| 11n | ex | less_ab | 1.35 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11o | bt | litSymLess:b: | 13.2 | 8.02 | 2.00 | 8.02 | 2.00 |
| 11o | ex | lit_sym_less | 2.67 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11p | bt | typedStrLess:a:b: | 2.15 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11p | ex | less_ab | 1.43 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11q | bt | sumIntervalDo: | 892 | 414 | 255 | 414 | 255 |
| 11q | ex | sum_recursive | 60.6 | 103 | 0.00 | 103 | 0.00 |
| 11q | ex | sum_reduce_range | 183 | 253 | 0.00 | 253 | 0.00 |
| 11r | bt | sumWhile: | 226 | 305 | 8.00 | 305 | 8.00 |
| 11r | ex | sum_recursive | 56.1 | 103 | 0.00 | 103 | 0.00 |
| 11r | ex | sum_reduce_range | 189 | 253 | 0.00 | 253 | 0.00 |
| 12a | bt | classOf:p: | 10.9 | 2.04 | 4.00 | 2.04 | 4.00 |
| 12a | ex | struct_of | 2.31 | 1.00 | 0.00 | 1.00 | 0.00 |
| 12b | bt | isKindOf:p: | 75.4 | 15.1 | 15.0 | 15.1 | 15.0 |
| 12b | ex | is_struct_check | 1.72 | 1.00 | 0.00 | 1.00 | 0.00 |
| 12c | bt | isKindOfBuiltin:s: | 28.3 | 3.00 | 0.00 | 3.00 | 0.00 |
| 12c | ex | is_binary_check | 2.07 | 1.00 | 0.00 | 1.00 | 0.00 |
| 13a | bt | ffiInt:a: | 6.22 | 2.00 | 0.00 | 2.00 | 0.00 |
| 13a | ex | apply_phash2 | 5.72 | 2.00 | 0.00 | 2.00 | 0.00 |
| 13a | ex | direct_phash2 | 5.73 | 2.00 | 0.00 | 2.00 | 0.00 |
| 13b | bt | ffiBinary:a: | 8.70 | 2.01 | 3.00 | 2.01 | 3.00 |
| 13b | ex | apply_integer_to_binary | 8.82 | 2.01 | 3.00 | 2.01 | 3.00 |
| 13b | ex | direct_integer_to_binary | 8.65 | 2.01 | 3.00 | 2.01 | 3.00 |
| 13c | bt | ffiOkTuple:d: | 11.7 | 5.10 | 10.0 | 5.10 | 10.0 |
| 13c | ex | apply_maps_find | 5.81 | 2.01 | 3.00 | 2.01 | 3.00 |
| 13c | ex | direct_maps_find | 5.46 | 2.01 | 3.00 | 2.01 | 3.00 |
| 13d | bt | ffiOk: | 7.09 | 6.06 | 7.00 | 6.06 | 7.00 |
| 13d | ex | apply_ffi_ok | 2.59 | 3.00 | 0.00 | 3.00 | 0.00 |
| 13e | bt | ffiBinaryArg:s: | 11.1 | 2.00 | 0.00 | 2.00 | 0.00 |
| 13e | ex | apply_phash2 | 9.99 | 2.00 | 0.00 | 2.00 | 0.00 |
| 13e | ex | direct_phash2 | 10.0 | 2.00 | 0.00 | 2.00 | 0.00 |
| 14a | bt | tupleAt:t: | 5.22 | 4.00 | 0.00 | 4.00 | 0.00 |
| 14a | ex | tuple_elem | 1.11 | 1.00 | 0.00 | 1.00 | 0.00 |
| 14b | bt | classReference: | 10.3 | 2.00 | 0.00 | 2.00 | 0.00 |
| 14b | ex | module_ref | 0.75 | 1.00 | 0.00 | 1.00 | 0.00 |
| 15a | bt | poolStartTerminate:pool: | 5316 | 359 | 464 | 197 | 256 |
| 15a | ex | pool_start_terminate | 3170 | 278 | 317 | 75.2 | 58.0 |
| 15b | bt | cappedPoolStartTerminate:pool: | 7599 | 428 | 597 | 223 | 318 |
| 15b | ex | pool_start_terminate | 3173 | 278 | 317 | 75.2 | 58.0 |
| 16a | bt | asyncStartRun: | 2739 | 42.2 | 42.0 | 42.2 | 42.0 |
| 16a | ex | gen_async_run | 783 | 21.0 | 21.0 | 21.0 | 21.0 |
| 16a | ex | gen_start_monitor_run | 970 | 36.3 | 55.0 | 36.3 | 55.0 |
| 16a | ex | spawn_monitor_exit | 530 | 11.0 | 17.0 | 11.0 | 17.0 |
| 16b | bt | asyncStartRunWith: | 2761 | 42.2 | 42.0 | 42.2 | 42.0 |
| 16b | ex | gen_async_run | 790 | 21.0 | 21.0 | 21.0 | 21.0 |
| 16b | ex | gen_start_monitor_run | 965 | 36.3 | 55.0 | 36.3 | 55.0 |
| 16b | ex | spawn_monitor_exit | 535 | 11.0 | 17.0 | 11.0 | 17.0 |
| 16c | bt | spawnStop: | 3416 | 98.2 | 144 | 98.2 | 144 |
| 16c | ex | gen_start_stop | 1682 | 74.2 | 83.0 | 74.2 | 83.0 |
| 16d | bt | asyncStartBatch: | 211593 | 4049 | 4486 | 4048 | 4486 |
| 16d | ex | gen_async_run_batch | 87524 | 2943 | 2300 | 2943 | 2300 |
| 16d | ex | spawn_monitor_batch | 69036 | 2022 | 1900 | 2022 | 1900 |
