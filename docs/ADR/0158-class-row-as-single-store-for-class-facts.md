# ADR 0158: The ETS Class Row as the Single Store for Class Facts, and the Future of the Per-Class Process

## Status
Proposed

This ADR does not decide the two questions the issue marks as the owner's: whether removing the per-class process is wanted at all, and whether a class object's identity may change. It lays out what the code says about each, and recommends a staging in which the first two stages are worth doing whichever way those are decided. See [Questions for the owner](#questions-for-the-owner).

## Context

### The problem

A class at runtime is a `gen_server` (`beamtalk_object_class`) whose state is `#class_state{}`, 23 fields (`beamtalk_object_class.erl:104-152`) *(read)*. The same facts are kept in four other places:

| Store | Role |
|---|---|
| `#class_state{}` in the class process | nominal truth |
| the class process's dictionary | mirror for self-calls (`beamtalk_class_name`, `_module`, `_is_abstract`, `_field_defaults`, `_instance_methods`; `beamtalk_object_class.erl:921-925`) |
| ETS `beamtalk_class_metadata` row, plus per-method record, runtime-fun and subclass-index tables | the mirror every other reader uses |
| ETS reverse indexes (`beamtalk_class_pids`, `beamtalk_loaded_classes`, backing-module index) | lookups |
| derived cache, per-process memos, `persistent_term` shadow flags and static-call maps | three caches with three invalidation schemes |

Readers go "ETS first, `gen_server:call` fallback" (`beamtalk_object_class_read.erl`). BT-5908 (beamtalk#6172) made the row itself atomic: `beamtalk_class_metadata:publish/3` builds the whole row and writes it in one `ets:insert`. That is the precondition for this ADR. A row that is complete on every insert can be the truth. A row written in ten steps could only ever be a mirror.

ADR 0153 §5 says the class process "stays, as the owner of the class object: registration, metadata, reload, the method tables. Whether the process-bound selectors can leave it is a separate question, not decided here." This is that question.

### What the process costs today

Counted from the code, not from the issue text:

- **Self-call guards.** The issue says 64 `=:= self()` / `calling_self` guards. That does not reproduce. Across `beamtalk_object_class*.erl`, `beamtalk_class_*.erl` and `beamtalk_dispatch.erl` there are 17 guards in code (23 lines by a looser grep) plus about 11 in comments. Over all of `beamtalk_runtime/src`, including actors and supervisors, there are 73 matching lines. Each guard avoids a `gen_server:call` to oneself (`beamtalk_object_class.erl:354,366,407,1745`; `beamtalk_class_dispatch.erl:206-212,389,1294`; `beamtalk_class_dispatch_self.erl:166`) *(read)*. The number is smaller than the issue says. The reason for them is real.
- **Crash recovery machinery.** `beamtalk_class_dispatch_recovery` (217 lines), `beamtalk_class_monitor` (336 lines, restart budget 3 per 30 s), the `beamtalk_class_pids` pid→name table that keeps up to 8 dead incarnations per class, owner-stamped rows with `delete_if_owner`, and `beamtalk_class_sup` (`simple_one_for_one`, `temporary`, intensity 0) *(read)*. Together with `restart_class` they exist so that a class object holding a dead pid can find its class again.
- **Stale references.** A class object is `#beamtalk_object{class = 'Foo class', class_mod, pid}` (`beamtalk.hrl:58`). It embeds the pid. After a restart, a held reference holds a dead pid and recovers lazily on the next send. It is not `==` to a freshly fetched `Foo`, and its `hash` (`erlang:phash2` over the whole tuple, `beamtalk_object_ops.erl:157-158`) differs *(read; the inequality is inferred from structural equality)*.
- **Selector resolution in twelve places.** The issue says eight. A survey finds twelve or more distinct selector→implementation resolvers (table in [§6](#6-one-resolver)), several documented as "twin" or "mirrors" (`beamtalk_dispatch.erl:458`, `beamtalk_class_dispatch.erl:1956`, `beamtalk_hierarchy_docs.erl:74`).
- **Cost per new fact.** A new class fact needs a `#class_state{}` field, a row field, a publish step and an invalidation.

### What the process is still needed for

`beamtalk_object_class` has 33 `handle_call` clauses, one `handle_cast` and an empty `handle_info` *(read)*:

| Kind | Count | Clauses |
|---|--:|---|
| **Read**, servable from the row and the method-record tables today | 20 | `methods`, `superclass`, `class_name`, `module_name`, `get_module`, `method`, `class_method`, `get_method_return_type`, `get_class_method_return_type`, `instance_variables`, `field_defaults`, `is_sealed`, `shape_version`, `is_typed`, `is_internal`, `is_abstract`, `get_local_class_methods`, `get_instance_methods`, `get_doc`, `initialize` (constant `{ok, nil}`) |
| **Write**, read-modify-write of `#class_state{}`, already publishing to ETS | 8 | `rename_class`, `put_method`, `put_class_method`, `remove_class_method`, `update_class`, `set_doc`, `set_method_doc`, `is_constructible` |
| **Execute** user or instantiation code | 5 | `spawn`, `new` (abstract), `new`, `class_method_call` (two shapes) |

`beamtalk_object_class_read.erl` already answers most of the 20 reads from ETS and calls the process only on a miss. So the process is a read path in name only. What it still provides is: a single writer, the run-in-class-process route for the process-bound selectors, and the pid that is the class object's identity.

Two fields of `#class_state{}` are not in the row: `shadowed_class_methods` (the BT-4438 stash `remove_class_method` uses to restore a selector a runtime fun replaced, read only at `beamtalk_object_class.erl:1864-1985`) and `is_constructible`, a lazy cache that `ensure_is_constructible` recomputes from the module (`beamtalk_class_instantiation.erl:874-899`). The first would have to move into a row or side table. The second is recomputable.

### Why the process-bound list is shorter than ADR 0153 says

ADR 0153 §5 gives three reasons for the process-bound selectors. Reading the code, two of the three are out of date and the third is half-true *(read)*:

| Selectors | ADR 0153 §5 reason | What the code shows |
|---|---|---|
| `new`, `new:`, `startLink`, `startLink:` | "`basicNew` reads the class name and module from the class process's dictionary" | The compiled `basicNew` / `basicNewWith` bodies pass a closure-captured class name and module to `class_self_new` (`intrinsic_bodies.rs:405-446`). The pdict is read only on a class's send to itself and in `generic_field_defaults` (`beamtalk_class_instantiation.erl:530`), which falls back to the row. What actually keeps `new` off the caller is `call_new` (`beamtalk_object_class.erl:1468-1539`): `constructor_shadowed`, `has_class_new_in_chain` (a superclass walk by `gen_server:call`, with a `SuperPid =:= self()` guard at 1745), `inherits_user_class_new` and the `is_constructible` cache. The caller already builds directly in the common case (`lookup_direct_constructor`, `beamtalk_class_dispatch.erl:214-247`). `startLink` has no dedicated clause: the selector is on the list so the class-side body runs in the class process, and for a `Supervisor` that process is `supervisor:start_link`'s parent (`stdlib/src/supervisor.bt:124`; the link-parent reading is *inferred* from the comment at `beamtalk_supervisor.erl:2215-2220`) |
| `spawn`, `spawnWith:` | "dedicated clauses" | True: `beamtalk_class_dispatch.erl:248-255` calls `gen_server:call(P, {spawn, Args})`, handled at `beamtalk_object_class.erl:995`. But `do_handle_spawn` (`beamtalk_class_instantiation.erl:117-185`) needs only the name, module and `is_abstract`, all in the row. `safe_spawn` is unlinked by default (`beamtalk_actor.erl:~505-540`), so no link to the class process is created. Supervisor and DynamicSupervisor classes already start in the caller (`beamtalk_class_dispatch.erl:151-161`) |
| `supervise`, `spawnAs:`, `spawnWith:as:` | already started in the caller (ADR 0135 §1; `beamtalk_class_dispatch.erl:146-153`) | Nothing to change: they are on the list but do not run in the class process |
| `runAll`, `runAll:`, `run:`, `run:method:` | "need the gen_server's `noreply`" | `beamtalk_test_case:spawn_test_execution/6` (`runtime/apps/beamtalk_stdlib/src/beamtalk_test_case.erl:1446`) already spawns a fresh process and answers the original caller with `gen_server:reply`. The run itself is not in the class process. Only the reply plumbing is |

So the issue's suspicion that the reasons "look incidental" is correct for `new`, `new:`, `spawn` and the `TestCase` selectors. The real blockers are narrower, and listed in [§3](#3-how-new-new-and-spawn-run-in-the-caller).

### Constraints

- Hot reload and ClassBuilder must keep working (ADR 0084, ADR 0142).
- Distribution already ships class objects by name (see [§5](#5-class-object-identity)), so the wire format may not need to change at all.
- The `ThreadedIr`, banned-pattern and "no duplicate implementations" rules in `AGENTS.md` apply to anything built from this.
- A class's static call sites read `persistent_term` inline from generated Core Erlang (ADR 0142). Whatever replaces them must not slow that read.

## Decision

This section is the **proposal**. Status is Proposed; items marked **(owner)** wait on the owner and are not decided here.

### 1. The row is the only store. It is written by one whole-row insert built from `ClassInfo`

Answer to the first question: **yes**, with three additions to the row so that nothing is read from `#class_state{}`:

- `shadowed_class_methods` moves into the per-method record table (a `shadowed` field on the record of the runtime fun that replaced it), because it is keyed by selector and must change atomically with that record.
- `is_constructible` moves into `beamtalk_class_derived_cache` under a `{constructible, Class}` key, or is computed at publish time. It is a function of the module and the superclass chain, and both are already published.
- The process-dictionary mirror is deleted. Self-call guards that read it fall away with stage (iii). Until then they read the row.

Per-method records and runtime funs cannot ride in the same insert (BT-5908 orders them around it: new entries before the row, stale entries after). That ordering is the one exception to "one insert", and it stays. The row carries a monotonically increasing `version` so that a reader that needs a consistent view of row plus records can detect a torn one by re-reading.

### 2. Writers are serialised by a per-class lock, not by a process **(owner: only if the process is removed)**

If the process stays (Option B below), nothing changes: its mailbox is the lock. If it goes (Option C), writers need a lock, and the codebase already has one:

- `beamtalk_fifo_lock:with_lock/2`, a node-local FIFO mutex, used today by supervisor starts and `remove_module_less_class` (`beamtalk_class_registry.erl:~1293`). The code base moved off `global:set_lock` (`beamtalk_fifo_lock.erl:12`).
- The workspace class edit lock (`beamtalk_workspace_class_lock`, FIFO, re-entrant, ordered keys) is a **workspace** feature, reached through `beamtalk_workspace_callback:with_class_edit_lock`. With no workspace registered, `Fun()` just runs. It orders edits by people and tools. It was never the runtime's writer lock, and should stay a layer above it.

The writer set is small and known: `on_load` registration, `ClassBuilder` registration (`beamtalk_class_builder.erl:258-269`, today decided by the registered-name race `{already_started, _}`), `update_class` (`beamtalk_class_builder.erl:267`, `beamtalk_bootstrap_stub.erl:73`), `remove_class_method` (`beamtalk_class_refactor.erl:221`), `rename` (`beamtalk_class_refactor.erl:1085`), `set_doc`, `set_method_doc`. `put_method` and `put_class_method` have no production caller outside the module *(inferred from grep)*, so they can become test helpers or go.

Table ownership is not a new problem: the metadata tables already have an heir owned by the app master (`beamtalk_class_metadata.erl:40-46`), so rows outlive any class process today and would outlive none. Registration needs `ets:insert_new` (claim) before `publish/3` (fill), so that two simultaneous loads of one class cannot both think they are first. Every read-modify-write (`call_put_method`, `call_put_class_method`, `do_remove_class_method`, `set_method_doc` rebuild all records from a snapshot of state) must run under the class's lock and re-read the row inside it.

A registrar `gen_server` (one process for all classes, or one per package) is the alternative to a lock. It is simpler to reason about and puts the whole write path back behind a mailbox. It costs one hop per write and nothing per read. I recommend the per-class `beamtalk_fifo_lock`, because class writes are rare and the lock exists, but either is correct.

### 3. How `new`, `new:` and `spawn` run in the caller

Answer to the third and fourth questions. From the row alone, a caller needs:

| Need | Source |
|---|---|
| abstract check (`abstract_class_error`) | `lookup_is_abstract/1`, already exists |
| name and module | row |
| `constructor_shadowed`, `inherits_user_class_new` | row facts (`constructor`, `constant`, `caller_safe` fields BT-5908 added) |
| `has_class_new_in_chain` | one resolver call ([§6](#6-one-resolver)) instead of a `gen_server` walk |
| `is_constructible` | derived cache or publish-time, per [§1](#1-the-row-is-the-only-store-it-is-written-by-one-whole-row-insert-built-from-classinfo) |
| `spawn` | `beamtalk_class_instantiation:do_handle_spawn/…`, called directly |
| `TestCase` `runAll` etc. | `spawn_test_execution/6` with the caller as the reply target; the `noreply` disappears |

The process-bound list in `class_info.rs:489-503` (13 selectors) would shrink to the selectors that really need a particular process. *(ADR 0153 cites lines 507-539, which no longer match.)* The candidates that stay are `startLink` and `startLink:` for `Supervisor` and `DynamicSupervisor` classes, until it is decided who the link parent should be. Today the class process is the parent. A caller-run `startLink` makes the *caller* the parent. For a supervisor started from a short-lived REPL evaluation process, that is a behaviour change. It is a bug-in-waiting, not an incidental detail, and it is why `startLink` is the last selector to move.

Blockers found, to be dealt with in stage (i):

- `beamtalk_dispatch_caller_pid` is set only in the class process.
- `instantiation_call_timeout` and the 5-minute test timeout are `gen_server:call` timeouts. An in-caller run has no bound unless the caller adds one.
- `ClassSelf.pid` still identifies the class to static call keys, the pg group `beamtalk_classes` and `class_name_for_pid`. These move under [§5](#5-class-object-identity), not under this stage.

```beamtalk
// Unchanged for users:
c := Counter spawn.            // => a Counter
SampleTestCase runAll.         // => a TestResult
Shape new.                     // => Error: Shape is abstract (instantiation_error), same as today
```

### 4. Staging

The issue proposes (i) `new`/`spawn` in the caller, (ii) delete `#class_state{}` reads, (iii) drop the process. I agree with the order and add what each lands on its own and what protects it.

| Stage | Lands | Independent? | Safety net (existing unless marked new) |
|---|---|---|---|
| (i) `new`, `new:`, `spawn`, `spawnWith:`, `TestCase` runs in the caller; shrink `PROCESS_BOUND_CLASS_SELECTORS` | removes the abstract/constructible/chain calls into the process; fixes the ADR 0153 §5 table | yes | `stdlib/test/*` BUnit suites, `just test-stdlib`, `beamtalk_class_instantiation` EUnit, ADR 0142 in-caller tests; **new**: a test that every selector removed from the list is also callable from a process that is not the class process, with the class process suspended (`sys:suspend`), proving the call never reaches it |
| (ii) read-only clauses answered from the row; `#class_state{}` reads deleted; `shadowed_class_methods` and `is_constructible` moved; pdict mirror deleted | process is a writer only | yes, after (i) | `beamtalk_class_metadata_tests`, `beamtalk_object_class_tests`, `beamtalk_class_publish_pin_tests` (its fixtures are pinned to the write order), `beamtalk_hot_reload_tests`; **new**: a property test that, for every class in the stdlib, each of the 20 read clauses returns the same value from the row as from `#class_state{}`, run before the clauses are deleted |
| (iii) drop the per-class process: registrar or lock for writers, `on_load` writes the row, delete recovery, monitor, pid table, owner-stamping, 17 guards | the large deletion | needs the owner's decisions on identity ([§5](#5-class-object-identity)) and on whether to do it at all | all of the above plus `just test-repl-protocol`, `just test-corpus`, the distribution suites (`beamtalk_dist_*`), **new**: a concurrent-writers test (N processes republishing, adding and removing methods on one class, readers asserting whole-row consistency, as BT-5908 did for `publish/3`) |
| (iv) class objects get their own tuple tag | removes the `" class"`-suffix read on every send | needs (iii)'s identity | codegen conformance fixture (`util.rs:89,521`) |
| (v) one resolver; cache collapse | see [§6](#6-one-resolver) and [§7](#7-caches) | mostly independent of (iii) | dispatch-overhead and derived-cache benchmarks, below |

Stages (i) and (ii) shrink the process to a writer and leave class identity alone, so they carry no wire or identity risk. They are worth doing even if the owner decides to keep the process, because they delete code that exists only to route around it.

### 5. Class object identity

Answer to the fifth question. This is the decision most likely to need the owner.

**Today.** A class object is `{beamtalk_object, 'Foo class', FooMod, ClassPid}`. Receiver kind is decided by `beamtalk_message_dispatch:classify_receiver/1` (`beamtalk_message_dispatch.erl:~347-377`): not a `#beamtalk_object{}` → primitive; class field `'Metaclass'` → metaclass; `is_class_name(ClassField)`, which is an atom-suffix check done by a guard with `binary_part` (`beamtalk_class_registry.erl:~750-768`), → class; otherwise actor or dead. About 36 call sites use `is_class_name` / `is_class_object` and about 12 more hand-roll the suffix. The pid slot is read at about 70 pattern sites in 28 files.

**Distribution is already pid-free.** ADR 0126 §5.1/§5.5 and `beamtalk_wire.erl:~364` encode a class object as `{'$beamtalk_class_ref', ClassName}` and resolve it against the *receiving* node's registry on decode, raising `class_not_found` if the receiving node does not have it. The reason, given there, is that shipping a remote class pid would silently run blocks on the peer (spike BT-3579). The REPL and MCP JSON render class objects by name (`beamtalk_repl_json.erl:249-255`). `beamtalk_dist_*` therefore need no format change. What a pid-free local identity *would* delete is the compensating code for the paths that bypass the wire: `local_class_pid/3` and `ensure_local_class_object` (`beamtalk_message_dispatch.erl:~379`, `beamtalk_wire.erl:~120-150`, BT-5274), for raw FFI, `erpc` results and raw messages.

**If the process goes, what is a class object?** There are three candidates:

| Identity | Shape | Receiver kind | Rename | Held reference after reload |
|---|---|---|---|---|
| **P. pid (today)** | `{beamtalk_object, 'Foo class', Mod, Pid}` | atom suffix | pid survives rename, tag does not | stale pid, lazy recovery |
| **N. name in the existing record** | `{beamtalk_object, 'Foo class', Mod, 'Foo'}` | atom suffix (unchanged) | held ref goes stale: tag atom changes | always valid by name |
| **T. own tuple tag** | `{'$beamtalk_class', 'Foo'}` and a metaclass counterpart | first tuple element | held ref goes stale on rename | always valid by name |

Findings that constrain the choice *(read unless marked)*:

- **Metaclass objects are named only through the pid.** `Foo class` is `#beamtalk_object{class = 'Metaclass', class_mod = beamtalk_metaclass_bt, pid = <Foo's pid>}`; `Foo class class` is the same tuple (ADR 0036). There is no name in the tuple. Any pid-free identity has to put the name in. That is a hard requirement for N and T.
- **Equality and hash.** `Foo == Foo` is structural equality on the tuple, so a restarted class makes an old reference unequal to a fresh one *(inferred)*. A name-based identity fixes this. A `Dictionary` keyed by a class object is today pid-sensitive and not stable across restart or node.
- **Rename.** `rename_class` keeps the pid and moves the dead incarnations (`rename_class_pids/2`, `beamtalk_class_registry.erl:968`). Under N or T a held reference to the old name goes stale. This is a **behaviour change** to specify, not an implementation detail.
- **Packages.** Class atoms are a flat namespace today (ADR 0031, ADR 0070): the registry has `{Package, ClassName}` rows only in the warning tables (`beamtalk_class_registry.erl:349,403`). Two same-named classes from different packages cannot coexist. A name-keyed identity makes that limit permanent unless the key becomes qualified. I did not find a collision test *(inferred)*.
- **Static-call maps and the owner memo key on the pid** (`beamtalk_class_shadow_flags.erl:88-93,174-181`; `class_method_owner(ClassPid, …)`) and would need re-keying by name.
- **Actors and classes share one record**, so changing the shape touches `is_actor`, `classify_receiver` and codegen's tuple emission.

**Recommendation on the shape, if the owner allows identity to change: T over N.** N keeps the suffix check, which is the thing the issue wants gone, and adds a field that means "pid" for actors and "name" for classes in the same position. T removes the atom-suffix read from every send and makes `classify_receiver` a tuple-tag match. T is also the larger change (about 70 pid pattern sites and the codegen tuple emission). N can be a stepping stone to T, because it changes only the contents of the pid slot.

**(owner)** whether any of P→N→T is acceptable, and what rename and package collisions should mean for a held reference.

### 6. One resolver

Answer to the eighth question. Twelve or more distinct selector→implementation resolvers exist *(read; `walk_or_warn` / `walk_ancestors` in `beamtalk_hierarchy` is already shared, so the duplication is in the per-node probe and the return shape)*:

| Resolver | Where | Side | Returns | Caches a miss |
|---|---|---|---|---|
| `find_class_side_method/3` | `beamtalk_class_dispatch.erl:890` | class | `{method,Class,Mod}` / `not_found` | no |
| `find_class_method_from_class/2` | `beamtalk_class_dispatch.erl:1886` | class | `{ok,Class,Mod}` / `not_found` | no |
| `class_method_owner/2` | `beamtalk_class_dispatch.erl:473` | class | 8-tuple `{owner,…}` / `decline` | yes |
| `has_local_class_method/2` | `beamtalk_class_dispatch.erl:~1962` | class | boolean | no |
| `resolve_owner/2` | `beamtalk_dispatch.erl:431` | instance | `{owner,Class,Mod}` / `miss` | hits only |
| `compute_step`, `class_chain_step/6`, `walk_in_class_chain/5` | `beamtalk_dispatch.erl:458,533` | instance | the invoked result or a DNU error | no |
| `inherited_target/2` | `beamtalk_dispatch.erl:242` | instance | `{compiled\|value,Owner,Mod}` / `slow` | yes, except unregistered |
| `instance_method_info/2` | `beamtalk_method_resolver.erl:119` | instance | `{ok,Info}` / `not_found` / `unpublished` | `not_found` only |
| `resolve_with_hierarchy/2`, `resolve_class_side/2` | `beamtalk_method_resolver.erl:181,211` | both, pid-based | CompiledMethod map / `nil` | no |
| `published_compiled_method/3` | `beamtalk_object_class_read.erl:~263` | both | map / `nil` | no |
| `find_inherited_class_method` | `beamtalk_object_class.erl:1687` | class | map / `nil` | no |
| `find_defining_class[_method]` | `beamtalk_hierarchy_docs.erl:66,78` | both | class atom | no |
| default-method owner walk | `beamtalk_default_method.erl:~80-110` | instance | owner / `none` / `unpublished` | no |
| `ancestor_defining` | `beamtalk_selector_refactor.erl:353` | both | `{ok,Anc}` / `none` | no |

`resolve(Class, Side, Selector) -> {Owner, Module, Convention} | miss` is feasible. The differences it has to absorb are: the probe (published selector lists, per-method records, or `has_method_local` with the reflection arms of compiled `dispatch/4`); the convention (`dispatch/4` for actors, value `dispatch/3`, a `class_<sel>` function, or an ADR 0084 runtime fun); the cycle policy (`walk_or_warn` logs, `walk_ancestors` does not); and a third outcome, `unpublished` (the class exists but its row is not yet there), which the pid-based resolvers need to avoid a self-call and which disappears with the process. Callers that want metadata would take `Owner` and read the record. The shape that would make the resolver the single place a "twin" comment could point at is a function over the row, with the walker passed once.

It would cache misses uniformly in the derived cache, which today caches a miss in only three of the twelve.

This can land before, after or without the process removal (stage v), and it is the stage with the largest deduplication payoff per line.

### 7. Caches

Answer to the seventh question. There are three schemes *(read)*:

1. **`beamtalk_class_derived_cache`.** One public `read_concurrency` ETS set of `{Key, Gen, Value}`; `Gen` is read from an `atomics` counter whose ref is put in `persistent_term` once and never replaced (`:294`). Any `beamtalk_class_metadata` write calls `invalidate/0` (`:179`), which bumps the counter and clears the table. A **generation scheme already exists here**.
2. **Per-process memo.** `{beamtalk_primitive, tagged_class_dispatch, Class}` → `{Gen, Resolved}` in the process dictionary (`beamtalk_primitive.erl:1190-1226`, key at `:58`), valid only while `Gen` equals the current generation. The issue's description of per-process memos in `beamtalk_class_dispatch` / `beamtalk_dispatch` did not hold: there are none there.
3. **`persistent_term` shadow flags and static-call maps** (`beamtalk_class_shadow_flags.erl`). Per-class and per-descendant invalidation, not global. It deliberately does not use the generation (`shadow_flags:77`, ADR 0142:214), because its hit path is one `persistent_term:get` plus a map match inline in generated code.

**Which `persistent_term` writes replace or erase an existing key** (each one triggers a global scan of every process heap) *(read)*:

| Write | Where | When |
|---|---|---|
| `erase` of a present key | `erase_if_present`, `beamtalk_class_shadow_flags.erl:491-495` | every class reload, class-side method write or class removal, for the class and each descendant |
| `put` onto an existing static-call map | `install_static_call_locked`, `:758-764` | every time a new static call target warms in a class that already has a map, so **also in steady state** |
| `put` replacing the raw flag | `set/3`, `:326` | only if the value differs (a rebuilt class's pid) |
| `put` of a new key | `:641`, `class_dispatch:2007` | no scan |

**Measured** (OTP 28, 4 logical CPUs shared with other work, so absolute numbers are noisy; scripts in `benchmarks/class-row-store/`, commands in [Measurements](#measurements)):

| Operation | ns/op | Note |
|---|--:|---|
| static class-side call (`dispatch-overhead` row c1) | 15.7 | one `persistent_term:get` plus a direct call |
| `persistent_term:get`, atom key | 6.0 (1 reader), 11.5 (8) | |
| process-dictionary memo hit | 3.2 (1), 5.6 (8) | |
| `atomics:get` | 24 (1), 40 (8) | |
| `ets:lookup_element`, one field of a 25-field row, `named_table` + `read_concurrency` | 108-110 (1), 181-185 (8) | derived cache's table options |
| same, plain table | 34 | table options alone are 3x |
| derived cache `fetch`, hit | 172-185 | flat across 1 to 4000 other keys; a hit copies the `{Key,Gen,Value}` tuple |
| dynamic class-side call, class in a variable (row c5) | 270-279 (26 reductions) | derived cache `fetch` + `body_route` read + message-dispatch chain |
| `gen_server:call`, trivial local server | 1028 (1 reader) | 4 and 8 readers queue on the one server, 12 and 20 µs, which is the point |
| `ets:insert`, whole 25-field row | 587 (1 writer) | multi-writer rows are contention on one key |
| `persistent_term:put` replacing a value | 30 µs call, **1.4 ms until all 1000 processes are scanned** (133 µs / 286 µs at 100 processes) | heaps ~19 KB; a put of a new key is about 2 µs |

What this says:

- **Reading from the row instead of the process is about 10x**: 108 ns for a field versus 1028 ns uncontended for a trivial call, which is far less than the real `handle_call` work. The fallback is not in the harness (no class-side `gen_server:call` row exists); the nearest proxy is the actor round trip (row p7, 1921 ns). Readers are not what the process is costing us today. The process matters on the write path and in code size.
- **Collapsing the static-call path into the derived cache is a regression.** A static hit goes from about 16 ns to the 170-185 ns of a `fetch` hit. Scheme 3 must not be folded into scheme 1 as it stands.
- **Making the cache cheaper is within reach.** The derived cache's `named_table` + `read_concurrency` combination costs 3x a plain table for a single-field read. A per-process, generation-tagged memo is 3-6 ns on a hit. That is the sound way to remove the *steady-state* replacing put (`install_static_call_locked`): hold warmed static targets in a per-process memo tagged with the generation, with the derived cache as the fallback, and keep the `persistent_term` key only for the write-once "this class is statically callable" fact. A cold process then pays an ETS read once per target instead of every process paying for a global scan each time a target warms.
- **Not measured:** how often a steady-state warm happens in a real session, and so the real aggregate scan cost; and the reload-time erase cost under a large process count. Both need a workload, and are what the implementing issue for stage (v) should measure before deciding.

Answer: **partly.** Schemes 1 and 2 are already one generation scheme. Scheme 3 can lose its steady-state replacements. It cannot join the generation scheme, and "no `persistent_term` value is ever replaced or erased" is not reachable, because reload and removal must erase a class's keys. The honest target is: *no replace on the warm path; erase only on reload and removal.*

### 8. A class object's own tuple tag

Answer to the ninth question. Covered in [§5](#5-class-object-identity): **T** removes the per-send suffix read. It is only meaningful once the pid is gone, and it is stage (iv). The `" class"` atom today is cached in `persistent_term` (`class_object_tag/1`, `beamtalk_class_registry.erl:~725`), so what T saves is the `binary_part` guard on the hot path, not an allocation. I did not measure it separately. The case for T is deleting about 48 suffix-checking sites and the possibility of confusing a user atom that ends in " class" with a class tag, not speed.

### Measurements

Run on 4 logical CPUs, OTP 28, a shared container (load average 1-2), so "8 readers" is 8 processes on 4 schedulers.

```bash
cd runtime && rebar3 compile
benchmarks/dispatch-overhead/run.sh cost                    # leaf costs
benchmarks/dispatch-overhead/run.sh time 9                  # median of 9 interleaved rounds, three runs
benchmarks/dispatch-overhead/run.sh time 9 c1 c2 c3 c5 p3   # twice more
benchmarks/class-row-store/run.sh                           # ETS / persistent_term / gen_server / replacement GC
```

Caveats, in plain terms:

- `dispatch-overhead/run.sh` ran against the installed runtime (`beamtalk 0.8.0-edge+e75d1ad`), not this working tree. The class-side paths in question have not changed since.
- `benchmarks/derived-cache/bench_fetch.escript` **fails as shipped**: it names git rev `7f38838`, which is not in a shallow clone. The numbers above are from a copy that runs only the current `ets` variant plus a miss cell, 2M iterations, median of 5, allocation cost subtracted. The derived-cache benchmark should be fixed to not depend on a historical rev. That is a separate small issue.
- The `persistent_term` heaps were `lists:seq(1,1200)`, about 19 KB, not 10 KB.
- The class-side `gen_server:call` fallback has no row in `dispatch-overhead`. Adding one is part of stage (i)'s safety net.

## Prior Art

| System | How a class or module is identified and stored | What it says for us |
|---|---|---|
| **Erlang/OTP** | A module is an atom. Code lives in the code server's tables, not in a process per module. Loading is `code:load_binary`; callers hold the atom, so a reload never stales a reference. `code_change` and two versions in flight is the hot-reload story | The closest fit: identity by name, state in tables. We are asking for that, with a registrar or lock where OTP uses the code server |
| **Elixir** | A module is an atom; protocols consolidate into a table; no per-module process | Same. Elixir's protocol consolidation is a generation-flavoured cache: rebuilt whole, read without locks |
| **Gleam** | Compile-time only. No runtime class store | Nothing to take |
| **Pharo / Squeak** | A class is an object in the image; identity is the object, so a class held in a variable *is* the class. Redefinition mutates the class in place (`become:`) so held references see the change | The behaviour we would like for held class references, and the reason for a stable identity. The mechanism (`become:`) assumes one image and is the thing `AGENTS.md` says to leave out. A name-keyed row gives the same observable result without it |
| **Newspeak** | Classes are values created by module instantiation; no global table | Supports the "no image mechanics" rule. Not a store design for us |
| **Akka / Pony / Dart** | A class or type is not an actor | Nothing to take. Neither makes a class a process |

The one place Beamtalk differs from Erlang is that a Beamtalk class is a first-class object with reflective, mutable method tables. A table row with a writer lock is what Erlang's code server is for modules, and Pharo's class dictionary is for the image.

## User Impact

- **Newcomer.** No change. `Counter spawn` and `Foo new` read the same. The visible improvement is that `Foo == Foo` stays true across a class reload and a class held in a variable keeps working after it (today a restart makes it stale).
- **Smalltalk developer.** Closer to Pharo's behaviour for held class references, achieved by name. The thing that changes is rename: a held reference to a renamed class goes stale under N and T (Pharo keeps it live). It should be raised in the rename documentation, or kept working by an alias entry in the row.
- **Erlang/Elixir developer.** `observer` would stop showing one process per class. `sys:get_state` on a class process stops working, and `ets:lookup(beamtalk_class_metadata, 'Foo')` is the replacement. Tools that did `whereis('Foo class')` break. A class is no longer addressable as a process, which matches how a module is. The wire format they see is unchanged.
- **Production operator.** Fewer processes and no class-crash recovery path to reason about, but more reliance on a single lock for writers. A hung writer under the lock blocks class edits for that class, where today it blocks the one class process. Reads are never blocked. Hot reload is a row publish, so a reload is atomic to readers where today the process serialises it.
- **Tooling developer.** One place to read class facts and one resolver. LSP and REPL surface parity (`docs/development/surface-parity.md`) gain a single source. Anything that called `gen_server:call` on a class pid must move to the row API.

## Steelman Analysis

### Option A: keep the process, finish BT-5908 only
- **Newcomer**: "It works now. Every change is risk with no visible benefit."
- **Smalltalk purist**: "A class that is a live object with its own mailbox is Smalltalk-shaped: you send it a message and it answers."
- **BEAM veteran**: "A process per stateful thing is OTP. The process is the lock, for free. A crash is contained and supervised."
- **Operator**: "I can `observer` the class and see its mailbox. The recovery path is exercised and known."
- **Language designer**: "The cost is real but local to the runtime. The language does not see it."

### Option B: shrink the process to a writer (stages i and ii)
- **Newcomer**: "I never see it, and `new` no longer takes a round trip through a shared process."
- **Smalltalk purist**: "Class-side `new` running in the caller is how it works in Pharo: it is just a method."
- **BEAM veteran**: "Reads from ETS, writes through one process: a standard single-writer, many-readers pattern."
- **Operator**: "The risky machinery (pid identity, recovery) is unchanged, while the hot paths stop depending on one process."
- **Language designer**: "It deletes the self-call guards that exist only to route around the process, and fixes ADR 0153's table, with no wire risk."

### Option C: no per-class process (stage iii), name-keyed identity
- **Newcomer**: "A held class never goes stale after I redefine it."
- **Smalltalk purist**: "Held class references staying valid across redefinition is the Smalltalk behaviour. The pid was an artefact."
- **BEAM veteran**: "A module is not a process. Identity by name is the Erlang way, and distribution already ships classes by name."
- **Operator**: "No class-crash recovery, no restart budget, no dead-incarnation table: fewer moving parts. A 'class died' incident cannot happen."
- **Language designer**: "One store, one writer rule, one resolver. A new class fact is one row field."

### Option D: lock-free (`ets:insert_new` + version CAS), no lock
- **BEAM veteran**: "No process, no lock, no `fifo_lock` queue; writers retry."
- **Language designer**: "Fewest components. Fits `persistent_term`-style immutable whole-row replacement."

### Tension points

- Operators and BEAM veterans split on A versus C: the process is also a containment boundary (a class that crashes in `init` takes out only itself) and a lock. C trades that for fewer parts.
- Smalltalk purists like C's stable identity but dislike rename invalidating references. Under P, rename keeps references live, and under N and T it does not.
- Language designers prefer C or D for elegance, and B for risk. This ADR recommends B first.

## Alternatives Considered

### A. Keep the per-class process; land BT-5908 and stop
The row remains a mirror of a truth that lives in the process. Every new fact still needs a record field, a row field, a publish step and an invalidation. The 17 self-call guards, the recovery machinery and the pid-in-class-object stay. **Not recommended**: BT-5908 already did the hard part (an atomic row), and leaving the process as truth wastes it. It is a defensible choice if the owner wants no identity change at all.

### B. Row is the truth; the process stays as the single writer (stages i and ii) — recommended
Reads and `new`/`spawn`/`TestCase` run from the row in the caller. The process is a serialising writer and the owner of the class object's identity. No wire or identity change. Removes the stale ADR 0153 table, the `call_new` calls into the process, 20 read clauses and the pdict mirror. Leaves `class_monitor`, recovery, the pid table, owner-stamping and the 17 guards (some become dead, and are removed as they do).

### C. No per-class process; row plus per-class lock; name-keyed identity (stage iii onward)
`on_load` and `ClassBuilder` write the row under `beamtalk_fifo_lock`. Class objects are by name (N, then T). Deletes the machinery above. Needs the owner's decisions in [§5](#5-class-object-identity). Largest change and largest payoff. **Recommended as the target, if the owner wants it**, and only after B has landed, because B proves the row can carry every read and every construction path before the process is removed.

### D. As C, but writers coordinate with `ets:insert_new` and a version field
No lock. Correct for whole-row replacement. Read-modify-write of per-method records spans several tables and a retry loop over them is harder to prove than a lock. The per-method tables are the reason. **Rejected** unless the method records are folded into the row.

### E. One registrar `gen_server` for all classes instead of a per-class lock
One process, one mailbox, all writes. Simple. It puts a hop and a mailbox on every class write and serialises unrelated classes. Class writes are rare, so the cost is small, and it is the more conservative form of C. **A reasonable variant of C**, not rejected. The owner can choose it at stage (iii).

## Consequences

### Positive
- One place holds class facts. A new fact is a row field and a publish.
- The `new` / `spawn` / `TestCase` paths stop depending on one process, and ADR 0153 §5's table becomes true.
- With stage (iii): about 17 self-call guards, `beamtalk_class_dispatch_recovery`, `beamtalk_class_monitor`, the pid table, owner-stamping and dead-incarnation pruning go. Class references never go stale on restart. `Foo == Foo` holds across reload.
- One resolver replaces a dozen, and caches misses uniformly.
- Steady-state `persistent_term` replacement can be removed from the warm path.

### Negative
- Stage (iii) is a large, cross-cutting change (about 70 pid pattern sites in 28 files, the metaclass shape, static-call keys, codegen's tuple emission).
- Writers need a lock the process gave for free, and read-modify-write paths must re-read inside it.
- Held class references go stale on rename under N and T.
- A class stops being observable as a process in `observer`.
- Same-named classes from different packages remain impossible unless the key is made qualified.
- A hung writer under the lock blocks edits to that class.

### Neutral
- The wire format is unchanged. Distribution already ships classes by name.
- The per-method record and runtime-fun tables stay separate from the row. The "one insert" has the BT-5908 ordering exception.
- The workspace class edit lock is untouched.
- Reads from ETS are about 10x a trivial `gen_server:call`, uncontended; the real fallback is slower again. Readers already use ETS first, so read latency is unchanged by this ADR.

## Implementation

Affected components: runtime (`beamtalk_object_class*`, `beamtalk_class_*`, `beamtalk_dispatch`, `beamtalk_message_dispatch`, `beamtalk_primitive`), compiler (`class_info.rs` process-bound list; codegen tuple emission for stage iv), REPL and MCP surfaces (class pid readers), distribution (no format change; local-pid patching deleted). Stages and their safety nets are in [§4](#4-staging). Each is a separate epic child after `/plan-adr`.

Single-source-of-truth notes for implementers (per `AGENTS.md`):

- The process-bound selector list is generated into metadata from Rust (`class_info.rs`). Shrinking it is a Rust change, and the Erlang side reads the generated list. Do not add a second list.
- The `" class"` tag rule crosses the Rust/Erlang boundary today through a conformance fixture (`util.rs:89,521`). Stage (iv) changes that fixture, not a comment.
- The resolver in [§6](#6-one-resolver) must absorb the twins by deleting them. A "twin" comment with no test that enforces it is not allowed to survive the change.
- Every read-clause equivalence test in stage (ii) must compare the row to `#class_state{}` before the clauses are deleted. Once deleted, the test is dropped with them. It does not stay as a mirror check.

## Migration Path

- Stages (i) and (ii): none visible to users.
- Stage (iii): user code that compared or held class objects across a restart sees fewer stale references, not more. Erlang code that called `whereis('Foo class')` or `gen_server:call` on a class pid must switch to the row API (`beamtalk_class_metadata`, `beamtalk_object_class_read`). The class edit lock keeps its API.
- Rename (stage iii, **owner**): either document that a held reference to the old name goes stale, or keep a short-lived alias row from the old name.

## Questions for the owner

These are the two issue-level questions this ADR does not decide, with what the code says about each:

1. **Is removing the per-class process wanted at all?** The code supports it: 20 of 33 clauses are already reads, the writers are a known short list, and the reasons ADR 0153 gives for the process-bound selectors do not hold. The costs are the lock the process gave for free, losing a containment boundary, and a large stage (iii). Stages (i), (ii), (v) and the cache change are worth doing either way.
2. **May a class object's identity change?** On the wire it need not: distribution already ships by name. In memory it changes the pid slot, the metaclass shape, rename and package semantics, and what `==` and `hash` mean across a reload. I recommend T over N if yes, and nothing beyond stages (i) and (ii) if no.

Two smaller choices for stage (iii) that I did not settle: per-class `beamtalk_fifo_lock` versus one registrar (E); and who the link parent of a `Supervisor` `startLink` should be once the class process is gone.

## References
- Related issues: BT-5916 (this ADR), BT-5908 (atomic class row publish, beamtalk#6172, merged)
- Related ADRs: ADR 0142 (class process owns only class state), ADR 0153 (remove class variables; §5 is the process-bound table), ADR 0084 (class-side runtime funs), ADR 0126 (distribution; §5.1/§5.5 class refs by name), ADR 0036 (metaclass tower), ADR 0031 and ADR 0070 (flat namespace and package namespaces)
- Documentation: `docs/internal/class-keyed-ets-tables-investigation.md`, `docs/development/architecture-principles.md` § Duplication & the Shared-Leaf-Module Pattern, `docs/beamtalk-principles.md` §4 (no image mechanics)
- Benchmarks: `benchmarks/dispatch-overhead`, `benchmarks/derived-cache`, `benchmarks/class-row-store`
