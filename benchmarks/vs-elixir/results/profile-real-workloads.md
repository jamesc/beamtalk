# Where real Catalina and Buccaneer traffic spends Beamtalk runtime time

The rows in this directory measure one operation each. This file counts how
often each of those operations happens in real traffic, so the rows can be
ranked by what they cost a program rather than by their ratio to Elixir.

## How it was measured

Both packages have a `bench_profile` mode: the bench client runs in one VM and
the server under test in another, which is traced for a fixed window
(`call_count` for exact counts, `call_time` for own-time shares).

| | Catalina | Buccaneer |
|---|---|---|
| Commit | `f6e0720` | `edcde4f` |
| Beamtalk | `0.9.0-dev+ff4e28688` (installed `dist/`) | same |
| Rows | `echo_c10_64B` (64 B echo, 10 connections), `accept_tcp` (connect, start a handler actor, one echo, reset; 32 workers) | `get_c10` (HTTP/1.1 keep-alive GET, 10 connections), `h2_get_10x10` (h2c, 10 connections x 10 streams) |
| Commands | `bench/run.sh bench_profile --impl catalina --row ROW --type call_count\|call_time --seconds 5 --top 100000` | `bench/run.sh bench_profile --impl buccaneer --row ROW --type call_count\|call_time --seconds 3 --top 100000`; cross-checked with `bench/run.sh bench_counts --request get --callers` |
| Machine | Apple M5 Max, 18 schedulers, OTP 28, shared with other work | same |

**Per-operation counts** divide every count by a function that runs exactly
once per operation in the same traced window: `gen_tcp:send/2` (echo),
`gen_tcp:accept/1` (churn), `pipeline:class_runRequest:...` (one per HTTP
request or h2 stream). The tools' own ops/s average over warm-up and
untraced time and overstate the window by about 2x. HTTP/1 and Catalina counts
come out as whole numbers, so each operation takes the same path; h2 counts
are means. Buccaneer's `get_c10` gives 1,663.7 calls per request, and the
deterministic `bench_counts` gives 1,663.4.

**Own-time shares** come from `call_time` with every function traced, which
adds a fixed cost per call: read them as a ranking, not as wall-time
fractions.

## Calls per operation

| | echo | churn (per connection) | HTTP/1 GET | h2 stream |
|---|--:|--:|--:|--:|
| All calls | 381 | 2,734 | 1,664 | 3,850 |
| Beamtalk runtime (`beamtalk_*`) | 194 (51%) | 1,189 (43%) | 667 (40%) | 1,328 (34%) |
| Generated (`bt@*`) | 70 (18%) | 320 (12%) | 581 (35%) | 1,480 (38%) |
| OTP | 117 (31%) | 1,215 (44%) | 416 (25%) | 1,033 (27%) |

## The mechanisms the vs-elixir rows measure, per operation

"n/r": not recorded for that row (the profile was not broken down that way).

| Mechanism | Rows | echo | churn | HTTP/1 GET | h2 stream |
|---|---|--:|--:|--:|--:|
| Send inside an actor through runtime dispatch (`self_dispatch_cell/3`, then `invoke_resolved/6`, `inherited_target/2`) | 7e, 7f | 6 | 27 | 7 | 19.8 |
| Actor state map walked for `__local__` temporaries (`strip_local_temps/1`; elements walked) | 7a-7g | 1 (12) | 6 (76) | 1 (13) | (33.5) |
| Class-side guard checks (`body_route/2`, `direct_call_ok/2`, `shadow_free/2`, `class_self_direct_ok/4`) | 3a-3c | n/r | n/r | ~110 | ~344 |
| `persistent_term:get/2` | 3a-3e, 2d, 2e | 23 | 141 | 132 | 279 |
| FFI call through the coercion proxy (`apply_with_coercion/6`) | 13a-13e | 3 | 21 | 27 | 32.7 |
| String unwrapping around FFI (`unwrap_string_args`, `deep_unwrap_strings`) | 13b, 13e | 6 | 24 | 102 | 142 |
| Untyped send (`beamtalk_message_dispatch:send/3`) | 4a-4c | 2 | 12 | 3 | 16.5 |
| Class-side send through the runtime (`class_send/3`) | 3d, 3e | 2 | 10 | 4 | 4.5 |
| Value constructor (`new`, keyword constructor) | 2b-2e | 1-2 | 4 | 13 | 15.4 |
| Functional copy (`with<Field>:`) | 2a | n/r | n/r | 30 | 85.5 |
| `Result` built from an FFI tuple (`from_tagged_tuple/1`) | 13c | 2 | 11 | 8 | 11.5 |
| Primitive dispatch through generated stdlib (`tuple`, `dictionary`, `integer:dispatch/3`) | 14a, 10a, 10b | n/r | n/r | 39 (tuple) | 56 + 63 + 62 |
| Actor start (`lifecycle_started/1`) | 16a-16d | 0 | 1 | 0 | 0 |
| Lifecycle announcement (`system_announce_safe/2`) | 16a-16d | 0 | 3 | 0 | 0 |
| Actor sync call (`sync_send/3`) / cast | 7a, 7c | 0 / 0 | 4 / 0 | 0 / 0 | 0.3 / 1 |
| `isKindOf:` (`inherits_from/2`) | 12b, 12c | 0 | 6 | 1 | 5 |

Buccaneer starts no Beamtalk actor per request or per stream: an h2 stream is
a plain `spawn_monitor` (BT-4469). Only Catalina's churn row starts one
actor per connection.

## Top runtime functions by own time

**Catalina echo:** `self_dispatch_cell/3` 5.7%, `strip_local_temps/1` 4.7%,
`invoke_resolved/6` 4.1%, `derived_cache:fetch/2` 3.7%, `actor_state:store/1`
3.5%, `unwrap_dispatch_result/2` 2.8%, `inherited_target/2` 2.6%,
`is_local_temp_key/1` 2.5%.

**Catalina churn:** `strip_local_temps/1` 3.8%, `self_dispatch_cell/3` 3.7%,
`derived_cache:fetch/2` 3.2%, `invoke_resolved/6` 2.9%, `actor_state:store/1`
2.7%, `is_local_temp_key/1` 2.1%; OTP `prim_inet` option encoding is 391
calls per connection.

**Buccaneer HTTP/1 by module:** `beamtalk_erlang_proxy` 9.8%,
`beamtalk_actor_send` 3.8%, `beamtalk_actor_state` 3.3%,
`beamtalk_class_shadow_flags` 3.3%, `beamtalk_class_dispatch` 2.9%,
`beamtalk_dispatch` 2.8%, `beamtalk_primitive` 2.7%.

**Buccaneer h2 by module:** `beamtalk_actor_send` 6.0%, `beamtalk_actor_state`
4.7%, `beamtalk_class_shadow_flags` 4.4%, `beamtalk_erlang_proxy` 3.8%,
`beamtalk_primitive` 3.0%; the send-inside-an-actor chain together is about
13%. That is traced own time, which inflates a chain of many cheap calls:
untraced, a self-send costs about 100 ns over a plain actor call (row 7f
against 7a) and an inherited one about 57 ns more (7e against 7f,
`results/bench-untraced-time.md`).

Each send inside an actor runs, besides the state cell's `take`, `store` and
`adapt`: `self_dispatch_cell/3`, `invoke_unrouted_or_routed/8`,
`invoke_resolved/6`, `inherited_target/2` (with an
`erlang:function_exported/3`), `class_derived_cache:fetch/2`,
`is_supervisor_instance/1`, `displayString_via_print_override/3`,
`unwrap_dispatch_result/2` and `reply_value/1`.
