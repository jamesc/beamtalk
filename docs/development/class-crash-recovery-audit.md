# Class crash recovery audit (BT-6241, phase 1)

Status: audit only, from before `beamtalk_class_registrar` (ADR 0167 §1): `start_or_update` is now `beamtalk_class_registrar:register/2`, and a class process starts without calling anybody. No code is removed. The owner decided (2026-12-14) to keep lazy recovery and remove `beamtalk_class_monitor`, behind the gate in this audit.

## Summary

| Bucket | Sites | Meaning |
|---|---|---|
| H | 45 | Handles `undefined` correctly for a crashed class (probe, guard, teardown, bootstrap, test helper, or already row-aware) |
| M | 57 | Has an `undefined` clause, but it answers "no such class", `nil`, `not_found` or a truncated result for a class whose row survives |
| A | 2 | Assumes a pid (no `undefined` clause) |
| X | 5 | Handles `undefined`, but cannot restart in place: they run inside a class process |

Total: 109 call sites of `beamtalk_class_registry:whereis_class/1` (directly, or through the `beamtalk_runtime_api:whereis_class/1` wrapper that the workspace app uses) in `runtime/apps/*/src`. The earlier count of 62 did not include the workspace callers that go through the wrapper. The definition, the wrapper itself and the monitor's own call (`beamtalk_class_monitor.erl:262`) are not counted.

The grep that produced the list: `grep -rn "whereis_class(" runtime/apps/*/src`, minus comments, `-spec` lines and the three exclusions above.

## What the audit shows

1. **Only 2 sites crash on a dead class.** Both can recover (see "Sites that assume a pid").
2. **The real work is the 57 "M" sites.** After the monitor is gone, the window in which `whereis_class/1` returns `undefined` for a class that still has a metadata row is no longer milliseconds. It lasts until something sends through a held pid, or calls `Beamtalk classNamed:`. These sites would then answer "class not found" for a class that exists. All but the 5 "X" sites can be fixed with one change: a single resolver, for example `beamtalk_class_registry:ensure_class/1`, that returns the pid, restarting through the budgeted lazy path when the row exists and the process does not. Most of the 57 are read-only REPL tooling (`:doc`, browse, completion), where the same swap applies.
3. **Lazy recovery is reached only from a held pid today.** `class_send_with_recovery/3` catches `noproc` from a pid. Nothing recovers a send by name: `beamtalk_class_registry:resolve_class_object/1` and `beamtalk_primitive:resolve_class_object/1` answer `undefined` and `{nocache, Name}` for a dead class. The one exception is `Beamtalk classNamed:` (`beamtalk_stdlib.erl:278`). So the eager monitor currently covers by-name resolution. Removing it moves that duty to the resolver in point 2.
4. **The 5 "X" sites cannot restart in place.** `beamtalk_class_sup` documents the constraint: `start_child/2` blocks the supervisor for the whole of `beamtalk_object_class:init/1`, and nothing reachable from a class process may start another class. The monitor restarts from its own process, so it never hits this. These five degrade (answer `false`, `none` or `class_not_found`) exactly as they do today inside the restart window. They would be fixed by reading ETS metadata instead of the pid, not by restarting.

## Sites that assume a pid: how each recovers

- `beamtalk_supervisor_class_call.erl:47` (`make_init_class_self/2`). It builds a class object from `whereis_class(Name)` with no check. It can recover: call the resolver from point 2, which restarts through the budgeted lazy path. It runs during supervisor init (`beamtalk_supervisor.erl:2290`), and the code comment says the class gen_server "may be blocked" there: the class that is starting the supervisor can be the caller. So a restart here is not shown to be deadlock-free (same constraint as the X sites). The class object is used only as a value object, so the safer fix is to take the pid from the metadata-based resolver without restarting, and keep the lazy restart for the first real send. Needs a test: kill the class, then start a supervisor from it.
- `beamtalk_class_builder.erl:269`. After `update_class/2` succeeds it returns `{ok, whereis_class(Name)}`. The window is a death between two calls, so the result is `{ok, undefined}` against a `pid()` spec. It can recover by retrying `start_or_update` once, or by taking the pid from `update_class`'s own reply. `start_or_update` already starts a dead class, which is why a redefine (d in the Phase 2 tests) works today.

No site assumes a pid and cannot recover.

## Sites that cannot restart in place (X)

All five run inside a class process (class gen_server, or a method body running in it):
`beamtalk_dispatch.erl:173` (`super`), `beamtalk_dispatch.erl:506` (`probe_class`), `beamtalk_object_class.erl:1719` (`has_class_new_in_chain`), `beamtalk_primitive.erl:1429` and `:1468` (`runtime_instance_method`).

A restart from there starts a child through `beamtalk_class_sup`, which blocks on the new class's `init/1`. If that `init/1` calls back into the class that asked, the supervisor, the asker and the new class deadlock. The sites are cheap to keep correct without a restart:

- `dispatch.erl:173` and `:506` can use `beamtalk_class_metadata:lookup_superclass/1` and the method tables (ETS, no pid).
- `primitive.erl:1429` and `:1468` look up *runtime-registered* methods, which live only in the process state. A dead class has none to offer, and a restart would not bring them back (hot patches are lost on restart, per `restart_class/1`'s own warning). `none` is the right answer.
- `object_class.erl:1719` reads superclass module facts that are in ETS.

I count these 5 as "cannot be restarted", not "cannot be made safe": none can crash, and each degrades the way it does today during the restart window. If the owner counts them as unsafe, the number is 5.

## Restart limit: what the monitor protects, and where lazy recovery needs it

What the monitor's limit does: `beamtalk_class_monitor` keeps up to 3 restarts per class in a 30 s window (`restart_within_budget/3`). When the budget is used up it logs, invalidates `beamtalk_class_derived_cache` and stops restarting that class.

What it does *not* protect, today:

- **The lazy path has no limit at all.** `handle_class_crash_recovery/3` calls `restart_class/1` on every `noproc`, whatever the monitor decided. After the monitor gives up, the next send restarts the class again, and so does each send after that. The budget only ever limited the *eager* part.
- **A class whose `init/1` always crashes.** The monitor stops after 3 tries. Lazy recovery tries once per send, each try a full `start_child` plus `init/1`, with an error log each time. The cost is unbounded and driven by callers.
- **A class that starts, then crashes on its first message.** Each send restarts it and crashes it again. The `try ... exit:{noproc,_}` in `handle_class_crash_recovery/3` turns the second failure into `class_not_found` ("crashed again immediately"), but the restart count is still unbounded.

Where the limit should live: in `beamtalk_class_registry:restart_class/1`, not in `beamtalk_class_dispatch_recovery`. Every recovery caller goes through `restart_class/1`: dispatch recovery, `Beamtalk classNamed:` (`beamtalk_stdlib.erl:282`) and the new resolver. A limit placed in the dispatch module would leave `classNamed:` and the resolver unbounded. The guard keeps per-class timestamps in an ETS table owned by the runtime (the callers are arbitrary processes, so it cannot be a gen_server state). It runs under a per-class `beamtalk_fifo_lock` (the same lock type `remove_module_less_class` already takes), so two callers cannot both spend the last slot. Past the limit it returns `{error, {restart_limit, Name, Max, WindowMs}}`, which `handle_class_crash_recovery/3` already maps to a structured `class_not_found`. I would keep the monitor's numbers (3 in 30 s) and add a short backoff only if the owner wants one, since a limit alone does not delay the retry.

## Behaviour the monitor provides that is not a restart

These are not in the brief's list, so Phase 2 has to cover them or the owner has to accept the change:

1. **Derived-cache invalidation.** On a failed restart or an exhausted budget the monitor calls `beamtalk_class_derived_cache:invalidate()`, because cached facts (the defining-method owner) read `whereis_class`. With no monitor, a class that dies and is not touched again leaves those facts stale. The lazy path must invalidate when it sees the death (`noproc`) and not only on failure.
2. **Static-call keys.** The monitor's `'DOWN'` handler invalidates them for any death, deliberate or not. Without it they hold a dead pid until a send through that call site hits `noproc` and the lazy restart's `publish/3` erases them. `class_ref_certified/3` checks `is_process_alive`; `static_call_ref/4` does not, so I have not shown that a dead pid is never served. Phase 2 needs a test for a call site nobody has sent through since the crash. The monitor's `init/1` sweep (`erase_all_static_call_keys/0`, BT-4316) also goes away. Its case, a death nobody observed, becomes the normal case, and `publish/3` on restart is then the only eraser.
3. **`ClassBuilder` classes.** A crashed module-less class is removed by `restart_class/1` and announced as `ClassRemoved` (BT-4646). The monitor does this immediately. Lazily, a crashed `ClassBuilder` class stays registered, with no process and no announcement, until something touches it. Subscribers to `ClassRemoved` see the removal late or never. This is a visible change.
4. **Removal races.** `unwatch/1` calls in `removeFromSystem`, `rename` and test teardown exist to stop the monitor resurrecting a class being removed. They go away with the monitor, and so does that class of race.

## Test impact

`beamtalk_class_monitor_tests.erl` (plus the `unwatch` and `monitored_by` calls in about a dozen other test files) would be edited in Phase 2. The cases that check restart behaviour move to the dispatch-recovery tests with their assertions intact. The cases that check monitor internals (the `sys:get_state` shape, watch ordering, re-adoption after a monitor crash) have no counterpart once the monitor is gone. They need the owner's call, since the rule is that no assertion is removed.

## Recommendation

Proceeding is feasible. It is more than a mechanical delete, so the owner should decide with these numbers in hand:

- 2 sites assume a pid and both can recover. 5 sites cannot restart in place and degrade harmlessly. 57 sites need the one resolver swap, which is the bulk of Phase 2.
- Lazy recovery needs the restart limit in `restart_class/1` first. Today it has none.
- Three behaviours must be preserved or knowingly changed: derived-cache invalidation, static-call keys on a call site nobody has sent through, and the late or missing `ClassRemoved` for a crashed `ClassBuilder` class.
- Keeping the monitor stays the safe option if the owner is not willing to accept item 3 of "Behaviour the monitor provides that is not a restart".

The sections below list every site.

## All sites

### A: assumes a pid (2)

| Site | Why |
|---|---|
| `beamtalk_runtime/src/beamtalk_supervisor_class_call.erl:47` | `class_object:new(Name, undefined)` is built with no check |
| `beamtalk_runtime/src/beamtalk_class_builder.erl:269` | Returns `{ok, whereis_class(Name)}` after `update_class`; spec says `pid()`, a death in between returns `{ok, undefined}` |

### X: handles `undefined`, restart not possible in place (5)

| Site | Why |
|---|---|
| `beamtalk_runtime/src/beamtalk_dispatch.erl:173` | `super` send raises `class_not_found` for a dead class. Runs inside class processes (see X1) |
| `beamtalk_runtime/src/beamtalk_dispatch.erl:506` | `probe_class` answers `unregistered` for a dead class. Runs inside class processes (see X1) |
| `beamtalk_runtime/src/beamtalk_object_class.erl:1719` | `has_class_new_in_chain` inside the class process: a dead superclass answers `false`. Cannot restart here (X1) |
| `beamtalk_runtime/src/beamtalk_primitive.erl:1429` | Runtime-method lookup inside the class process, answers `none`. Cannot restart here (X1) |
| `beamtalk_runtime/src/beamtalk_primitive.erl:1468` | Same, for the superclass. Cannot restart here (X1) |

### M: handles `undefined` as "no such class" (57)

| Site | Why |
|---|---|
| `beamtalk_runtime/src/beamtalk_protocol_registry.erl:915` | `'Protocol'` probe; a crashed Protocol class silently skips creating protocol class objects |
| `beamtalk_runtime/src/beamtalk_behaviour_intrinsics.erl:1463` | `removeFromSystem` of a crashed class raises `class_not_found` though the row survives |
| `beamtalk_runtime/src/beamtalk_behaviour_intrinsics.erl:2012` | Hierarchy walk stops at a dead class and returns a truncated result |
| `beamtalk_runtime/src/beamtalk_class_refactor.erl:666` | Rename collision check misses a crashed class that owns the target name |
| `beamtalk_runtime/src/beamtalk_class_registry.erl:256` | `resolve_class_object/1`, the central by-name resolver: a crashed class resolves to `undefined`. Callers: `class_dispatch:821`, `behaviour_intrinsics:1292,2052`, `native_api:129` |
| `beamtalk_runtime/src/beamtalk_class_registry.erl:270` | `backing_module/1` answers `undefined` for a crashed class |
| `beamtalk_runtime/src/beamtalk_class_registry.erl:1403` | Return-type walk reports `not_found` at a dead class |
| `beamtalk_runtime/src/beamtalk_object_class.erl:258` | `rename/2` of a crashed class returns `class_not_found` |
| `beamtalk_runtime/src/beamtalk_package.erl:99` | Package supervisor class lookup answers `nil` |
| `beamtalk_runtime/src/beamtalk_hierarchy_docs.erl:130` | Superclass walk ends at a dead superclass |
| `beamtalk_runtime/src/beamtalk_method_resolver.erl:73` | `>>` lookup raises "Class not found" for a crashed class |
| `beamtalk_runtime/src/beamtalk_method_resolver.erl:238` | Superclass step answers `none` for a dead superclass |
| `beamtalk_runtime/src/beamtalk_announcements.erl:2231` | Event payload carries `nil` instead of the class |
| `beamtalk_runtime/src/beamtalk_process_navigation.erl:1455` | Process view shows `nil` for a crashed class |
| `beamtalk_runtime/src/beamtalk_release.erl:114` | A crashed class drops out of the release shape table |
| `beamtalk_runtime/src/beamtalk_class_builder.erl:125` | Baseline superclass pid is `undefined` for a crashed superclass; subclass then registers with an "unknown" superclass |
| `beamtalk_runtime/src/beamtalk_class_builder.erl:215` | Crashed superclass is reported as `superclass_gone` |
| `beamtalk_runtime/src/beamtalk_class_builder.erl:339` | Superclass given by name resolves to `undefined` and is treated as unknown |
| `beamtalk_runtime/src/beamtalk_shape_migration.erl:236` | Hook validation skipped for a crashed class |
| `beamtalk_runtime/src/beamtalk_shape_migration.erl:300` | Migration hook returns `class_not_registered` for a crashed class |
| `beamtalk_runtime/src/beamtalk_primitive.erl:436` | `class_of_object_by_name/1` answers a bare atom (`nocache`) for a crashed class |
| `beamtalk_runtime/src/beamtalk_actor_registry.erl:506` | Native class candidates drop a crashed class |
| `beamtalk_stdlib/src/beamtalk_test_runner.erl:742` | Raises "Class not found in class registry" for a crashed test class |
| `SystemNavigation classesNamed:` | Loops over `Beamtalk classNamed:` and drops a class that answers `nil` (BT-6299; the Erlang `classesNamed/1` is gone) |
| `beamtalk_stdlib/src/beamtalk_interface.erl:759` | `Beamtalk classNamed:` through the interface falls to `resolve_metaclass_tag`, not to recovery |
| `beamtalk_stdlib/src/beamtalk_interface.erl:835` | Metaclass lookup answers `nil` |
| `beamtalk_stdlib/src/beamtalk_interface.erl:848` | `help:` answers `class_not_found` |
| `beamtalk_stdlib/src/beamtalk_interface.erl:864` | `help:` answers `class_not_found` |
| `beamtalk_stdlib/src/beamtalk_interface.erl:897` | `help:selector` answers `class_not_found` |
| `beamtalk_stdlib/src/beamtalk_interface.erl:927` | `help:selector` answers `class_not_found` |
| `beamtalk_workspace/src/beamtalk_repl_ops_dev_complete.erl:573` | Completion omits a crashed class |
| `beamtalk_workspace/src/beamtalk_repl_ops_dev_complete.erl:606` | Completion classifies a crashed class as "not a class" |
| `beamtalk_workspace/src/beamtalk_repl_ops_dev_complete.erl:642` | Same |
| `beamtalk_workspace/src/beamtalk_repl_ops_dev_complete.erl:677` | Same |
| `beamtalk_workspace/src/beamtalk_repl_ops_dev_complete.erl:728` | Completion hierarchy walk stops at a dead class |
| `beamtalk_workspace/src/beamtalk_repl_eval.erl:459` | Evaluating a class name answers `error` for a crashed class |
| `beamtalk_workspace/src/beamtalk_repl_docs.erl:60` | `:doc` answers `class_not_found` |
| `beamtalk_workspace/src/beamtalk_repl_docs.erl:153` | Same |
| `beamtalk_workspace/src/beamtalk_repl_docs.erl:188` | Same |
| `beamtalk_workspace/src/beamtalk_repl_docs.erl:227` | Same |
| `beamtalk_workspace/src/beamtalk_repl_ops_browse_native.erl:66` | Browse answers `not_found` |
| `beamtalk_workspace/src/beamtalk_repl_ops_browse_native.erl:521` | Delegate rows empty for a crashed class |
| `beamtalk_workspace/src/beamtalk_repl_ops_dev.erl:699` | `class_not_found` for a crashed class |
| `beamtalk_workspace/src/beamtalk_repl_ops_dev.erl:1121` | Method list empty |
| `beamtalk_workspace/src/beamtalk_repl_ops_dev.erl:1162` | Method list empty |
| `beamtalk_workspace/src/beamtalk_repl_ops_dev.erl:1198` | Defining class skipped |
| `beamtalk_workspace/src/beamtalk_repl_ops_dev.erl:1264` | Instance variables empty |
| `beamtalk_workspace/src/beamtalk_repl_ops_browse.erl:464` | `not_found` for a crashed class |
| `beamtalk_workspace/src/beamtalk_repl_ops_browse.erl:577` | `not_found` for a crashed class |
| `beamtalk_workspace/src/beamtalk_repl_ops_browse.erl:830` | `not_found` for a crashed class |
| `beamtalk_workspace/src/beamtalk_repl_ops_browse.erl:1095` | `class_not_found_message` for a crashed class |
| `beamtalk_workspace/src/beamtalk_repl_ops_browse.erl:1109` | Source file `null` |
| `beamtalk_workspace/src/beamtalk_repl_ops_browse.erl:1116` | Module `undefined` |
| `beamtalk_workspace/src/beamtalk_workspace_revert.erl:697` | Revert answers `nil` for a crashed class |
| `beamtalk_workspace/src/beamtalk_repl_row.erl:39` | Source file `null` |
| `beamtalk_workspace/src/beamtalk_repl_row.erl:52` | Origin reported as `project` even for a stdlib class |
| `beamtalk_workspace/src/beamtalk_workspace_interface_primitives.erl:989` | `lookup_class_object` answers `error` |

### H: handles `undefined` correctly (45)

| Site | Why |
|---|---|
| `beamtalk_runtime/src/beamtalk_protocol_registry.erl:920` | Idempotence check before create; undefined means create, which starts the process |
| `beamtalk_runtime/src/beamtalk_behaviour_intrinsics.erl:1066` | `isKindOfNamed/3` documents `undefined` as `undecided`; caller falls back to the slow path |
| `beamtalk_runtime/src/beamtalk_behaviour_intrinsics.erl:1120` | `is_pid` liveness probe, answer `undecided` on false |
| `beamtalk_runtime/src/beamtalk_class_refactor.erl:1138` | Post-install check of the class just created; undefined is an error by design |
| `beamtalk_runtime/src/beamtalk_class_refactor.erl:1142` | Old class already gone means nothing to stop |
| `beamtalk_runtime/src/beamtalk_runtime_app.erl:119` | Bootstrap guard (`Metaclass` not registered yet) |
| `beamtalk_runtime/src/beamtalk_class_registry.erl:1270` | `remove_module_less_class` re-check under the per-class lock |
| `beamtalk_runtime/src/beamtalk_node_monitor.erl:1438` | Already row-aware: dead process plus metadata row is `unsettled` |
| `beamtalk_runtime/src/beamtalk_object_class_teardown.erl:61` | Teardown must not resurrect: alive check before claiming |
| `beamtalk_runtime/src/beamtalk_object_class_teardown.erl:80` | Teardown re-check, must not restart |
| `beamtalk_runtime/src/beamtalk_object_class_teardown.erl:104` | Teardown re-check, must not restart |
| `beamtalk_runtime/src/beamtalk_object_class_teardown.erl:113` | Teardown re-check, must not restart |
| `beamtalk_runtime/src/beamtalk_stdlib.erl:278` | `Beamtalk classNamed:` already recovers (metadata row, then `restart_class/1`). Has no restart limit |
| `beamtalk_runtime/src/beamtalk_object_class.erl:300` | `update_class/2` is reached after `already_started`; undefined means it died in between, error is returned |
| `beamtalk_runtime/src/beamtalk_package.erl:174` | Falls back to `.app` metadata |
| `beamtalk_runtime/src/beamtalk_runtime_api.erl:227` | Handles undefined; module name only used for the removal result |
| `beamtalk_runtime/src/beamtalk_class_shadow_flags.erl:718` | `is_pid` guard; static-call install declines and sends use the dynamic path |
| `beamtalk_runtime/src/beamtalk_class_shadow_flags.erl:743` | Certification fails on a dead pid, by design |
| `beamtalk_runtime/src/beamtalk_class_shadow_flags.erl:790` | `is_pid` guard, install declines |
| `beamtalk_runtime/src/beamtalk_class_shadow_flags.erl:800` | `is_pid` guard, install declines |
| `beamtalk_runtime/src/beamtalk_primitive.erl:1598` | Falls back to the static module |
| `beamtalk_stdlib/src/beamtalk_test_case.erl:403` | Falls back to `resolve_module/1` |
| `beamtalk_stdlib/src/beamtalk_test_case.erl:1192` | Default timeout |
| `beamtalk_stdlib/src/beamtalk_test_case.erl:1675` | `orelse` falls through to the code check |
| `beamtalk_stdlib/src/beamtalk_test_runner.erl:777` | Source match answers `false` |
| `beamtalk_stdlib/src/beamtalk_test_runner.erl:956` | `is_serial` answers `false` |
| `beamtalk_stdlib/src/beamtalk_interface.erl:969` | Bootstrap class `Class`, falls back to "method not found" |
| `beamtalk_test_support/src/beamtalk_test_class.erl:61` | Test helper; undefined means already stopped |
| `beamtalk_test_support/src/beamtalk_test_class.erl:101` | Test helper; undefined means register the fixture |
| `beamtalk_test_support/src/beamtalk_test_class.erl:116` | Test helper waits for undefined on purpose |
| `beamtalk_test_support/src/beamtalk_test_class.erl:145` | Test helper; undefined means already stopped |
| `beamtalk_test_support/src/beamtalk_test_wait.erl:164` | Test helper waits for registration |
| `beamtalk_test_support/src/beamtalk_test_boot.erl:336` | Health probe |
| `beamtalk_workspace/src/beamtalk_repl_loader_newclass.erl:489` | "Is loaded" probe; a redefine goes through `start_or_update`, which starts the process |
| `beamtalk_workspace/src/beamtalk_repl_eval.erl:1181` | Stdlib check answers `none` |
| `beamtalk_workspace/src/beamtalk_repl_loader_changelog_entries.erl:840` | Falls back to the protocol module |
| `beamtalk_workspace/src/beamtalk_repl_loader_changelog_entries.erl:1265` | Falls back to the protocol file |
| `beamtalk_workspace/src/beamtalk_repl_loader_rewrite.erl:1110` | Undefined means nothing to restore |
| `beamtalk_workspace/src/beamtalk_repl_docs.erl:257` | Bootstrap class `Class`, empty protocol list |
| `beamtalk_workspace/src/beamtalk_repl_docs.erl:315` | Bootstrap class `Class`, `not_found` |
| `beamtalk_workspace/src/beamtalk_repl_docs.erl:508` | Bootstrap class `Class`, falls back to `'Class'` |
| `beamtalk_workspace/src/beamtalk_repl_ops_browse.erl:306` | Documented: rows carry null signature when "the class is not live" |
| `beamtalk_workspace/src/beamtalk_repl_loader_activate.erl:269` | Descendant skipped; activation path restarts through `start_or_update` |
| `beamtalk_workspace/src/beamtalk_workspace_interface_primitives.erl:1270` | Registered-class probe |
| `beamtalk_workspace/src/beamtalk_workspace_interface_primitives.erl:1295` | Logs a warning and skips |
