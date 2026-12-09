# ADR 0156: One Owner for Live-Image Edits and Per-Request Jobs in the Workspace

## Status
Proposed (2026-12-09)

This ADR is a proposal for owner review. It lays out the options, gives evidence from the code, and recommends one. It does **not** decide the two questions the issue reserves to the owner (see [Decisions reserved to the owner](#decisions-reserved-to-the-owner)). Nothing here is implemented.

## Context

BT-5917 came out of a structural review of the workspace runtime (`runtime/apps/beamtalk_workspace`). Three separate shapes were found. They share one cause: **work that changes the live image, or that takes a long time, runs in whichever process happened to ask for it**, and the code around it has grown guards for each place that is true.

### 1. Edits to the live image have no single owner

An edit installs code and records it in several stores. For a single method (`beamtalk_repl_loader_methods:install_method_with_source/10` → `load_recompiled_method/8`) the sequence is:

1. capture the signature generation (`beamtalk_repl_loader_recheck:capture_signature_generation/1`)
2. `code:load_binary/3` (`beamtalk_repl_loader_support:load_binary_scoped/4`)
3. activate the module (`beamtalk_repl_loader_activate:activate_module/2`: `register_class/0`, which also casts the new class metadata to the compiler server)
4. store the class source for every class in the module (`store_class_source/2` → `beamtalk_workspace_meta:set_class_source/2`)
5. emit the ChangeLog entry (`?ENTRIES:emit_change_entry/1`)
6. autoflush if enabled (`maybe_autoflush/1`)
7. re-check dependents (`beamtalk_repl_loader_recheck:maybe_trigger_recheck/4`)

There is no transaction. Steps 2 to 4 are the ones whose partial completion is visible to users (see [Finding: kill-mid-install](#finding-kill-mid-install-divergence)).

The edit runs in the calling process. The callers are the WebSocket handler (`save-method`, `save-class`, `flush`), the shell gen_server (`load_file`, `load_source`), the eval worker (a REPL `Class >> sel => …`), a class or `ClassBuilder` process (`removeFromSystem`, `register`), a dist RPC process, and the recheck worker.

`beamtalk_workspace_class_lock` serialises edits per class. It has grown to:

| | |
|---|---|
| Acquisition modes (7) | `with_class/2`, `with_classes/2`, `with_available/2`, `with_free/2`, `with_free/3` (shared), `with_discovered/2`, `with_discovered_payload/2` |
| Raise-instead-of-wait outcomes (3) | `{class_lock_order, New, Held}`, `{class_lock_busy, Key}`, `{class_lock_shared_holder, New, Shared}` |
| Tickets that each added a mode or an exception | BT-5415, 5724, 5743, 5844, 5850, 5858, and others named in its moduledoc |

Deadlock is avoided by **refusal**: a nested acquisition that sorts out of order is taken only if free, and otherwise raises `class_lock_busy`, which the user sees as "Class X is being changed by another edit". A restart of the lock server "forgets every lock", and the holder's later release just logs.

**Per-class parallelism buys little today.** Every edit path goes through `beamtalk_compiler_server`, whose moduledoc says it "owns the port process and serializes compilation requests" (30 s call budget), and `code:load_binary/3` is served by the single OTP `code_server`. What can overlap is the post-install work (ChangeLog, autoflush, recheck) and the read of stored source.

### 2. Long ops block the WebSocket process

`beamtalk_ws_handler:dispatch_protocol_op/4` answers only `eval` and `run-entry` asynchronously (`handle_eval_async/3`, `handle_run_entry_async/3`, with `pending_eval` correlation). Everything else (`test`, `test-all`, `load-project`, `flush`, `save-method`, `save-class`, …) goes to `default_protocol_op/3` and runs **inside the WebSocket process**. While one runs, that connection cannot read a frame, push output, or receive a cancel. `docs/development/surface-parity.md` says as much for tests: "the WebSocket transport serves a connection's requests one at a time, so a stop on the same connection waits behind the run".

That has produced three cancel mechanisms:

| Op | How to stop it | Where it is implemented |
|---|---|---|
| `eval`, `run-entry` | `interrupt` (optionally `target` = request `id`) on another connection | `beamtalk_repl_shell:handle_call({interrupt, TargetId}, …)` kills the worker |
| `test`, `test-all`, `load-tests` | `cancel-tests` with its own `run` id | `beamtalk_repl_test_runs`, plus a stop server, `beamtalk_repl_test_stops`, so a stop that arrives before the run registers is not lost |
| `load-project`, `flush`, `save-*`, … | none | n/a |

Clients open a second authenticated connection just to interrupt. The CLI does ("sends the interrupt over a throwaway connection", `docs/repl-protocol.md`), and so does the MCP client (`crates/beamtalk-mcp/src/client.rs`, `interrupt/0`).

BT-5906 (merged as #6167) bounded `printString` in REPL rendering. An unbounded `printString` in the WebSocket process is a symptom of the same shape; BT-5906 does not wait for this ADR and this ADR does not revisit it.

### 3. Session state lives in five places

| Place | Holds |
|---|---|
| shell gen_server tuple `{SessionId, State, Worker}` | the session `#state{}` (bindings, `loaded_modules`, `module_tracker`, counter, pending queues) |
| four pdict keys in the shell (`beamtalk_session_lifecycle`, `beamtalk_session_eval_queue`, `beamtalk_session_running_eval_id`, `$beamtalk_limited_eval_worker`) | attach/lifecycle, queued evals, running eval id, heap-limited worker |
| the worker's snapshot copy | the state passed into `do_eval/2` |
| `beamtalk_session_table` (ETS) | session id → shell pid |
| `#ws_state{}` in the WebSocket handler | connection, grant, `pending_eval`, subscriptions |

The worker returns a whole `#state{}` and the shell adopts it (`handle_info({eval_result, …})` in `beamtalk_repl_shell`). Changes the shell made while the worker ran reach the result only through bespoke queues (`pending_module_removals`, `pending_mutations`). A handler that is not covered by a queue, such as `clear_bindings` or `load_file`/`load_source` (which replace the shell's `State` directly while a worker is in flight), is not merged into the worker's returned state. This is a reading of the code, not a reproduction; it is orthogonal to the install question and is listed under [Open questions](#open-questions-for-the-first-implementation-issue).

## Finding: kill-mid-install divergence

> **Question (from the task):** can an eval or request that is killed partway through installing a method leave the loaded code and the stored source different?

**Yes. It reproduced.** Filed separately as [BT-5923](https://linear.app/beamtalk/issue/BT-5923) (Bug, priority High, runtime).

**Why it can happen (from the code).**

- A REPL `Class >> sel => …` is evaluated by `beamtalk_repl_eval:do_eval/2` in the eval worker spawned by `beamtalk_repl_shell:spawn_eval_worker/1`, and reaches `beamtalk_repl_loader:reload_method_definition/4` in that process.
- `interrupt` stops the worker with `erlang:demonitor(MonRef, [flush]), exit(WorkerPid, kill)` (`handle_call(interrupt, …)`), and the heap limit (`beamtalk_eval_limits:limit_heap/1`) also ends it as `killed`. `kill` cannot be trapped, so no `try … after` in the install can run.
- `load_recompiled_method/8` loads and activates the module first and stores the class source afterwards (`store_class_source/2`, then ChangeLog). The class lock is only mutual exclusion: the lock server monitors its holder and simply releases on `DOWN`. Nothing checks, completes or undoes a half-finished install.

**The test.** `t_kill_mid_install_diverges` in `runtime/apps/beamtalk_workspace/test/beamtalk_repl_loader_tests.erl` passes on the current runtime. It runs `reload_method_definition/4` in a spawned process, parks that process at the start of `beamtalk_workspace_meta:set_class_source/2` (a `meck` gate, the same technique as the BT-5724 race tests in that module), kills it with `exit(Pid, kill)`, and asserts:

| Observation after the kill | Result |
|---|---|
| `beamtalk_object_class:has_method_local(ClassPid, doubled)` | `true`: the method is live |
| stored class source (`beamtalk_workspace_meta:get_class_source/1`) | identical to before; does not mention `doubled` |
| ChangeLog entries for the class | none |
| after `install_method` of a second selector, `has_method_local(…, doubled)` | `false`: the next save recompiled from the stale stored source and dropped the live method |

**What it does and does not show.** The kill point is injected, not timed: it shows that the window exists, that nothing repairs it, and what the user sees afterwards. It does not measure how often a real Ctrl-C or a heap-limit kill lands in the window. That window includes `activate_module/2`, which makes synchronous calls into the class and compiler processes, so it is not a few instructions wide. The same shape applies to any path that stores source after a load (file load, reload, protocol install, rename), because they share `load_binary_scoped/4` and `store_class_source/2`; the test covers only the method-save path, and BT-5923 asks for the other call sites to be covered by the fix.

**Consequence for this ADR.** The recommended design stops an eval kill from reaching an install (the job is not a child of the caller) and repairs a crash inside one (roll-forward). Part A, phase 1 alone fixes BT-5923.

## Decision

### Recommendation

**Adopt one supervised single-writer edit executor and per-request job processes, in two separable parts.** Part A (the executor) fixes the divergence and removes the lock zoo. Part B (jobs) fixes cancellation and ops that block the socket. They can ship in either order, and Part A does not depend on Part B.

The recommendation is mine, with evidence below. Where the issue reserves a decision to the owner, I give options and mark a default, and the owner chooses.

### Part A: `beamtalk_workspace_edit_executor`

A gen_server under `beamtalk_workspace_sup`, never linked to an eval worker, a WebSocket handler or a class process.

```erlang
%% The one entry point for every path that installs code or writes stored source.
-spec run(Edit :: #{keys := [binary()], author := {binary(), human | agent},
                    wait := infinity | {deadline, pos_integer()} | no_wait},
          Fun :: fun((edit_ctx()) -> Result)) ->
    {ok, Result, Warnings :: [binary()]} | {error, #beamtalk_error{}}.
```

- **One writer.** Edits run one at a time, first come first served. `keys` is no longer a lock set. It names the classes touched, for the queue (the "waiting for edit of `Foo`" message), for logging, and for the one place that needs to know (see ClassBuilder below).
- **The edit runs in a job process the executor spawns and monitors**, not in the caller. The caller waits with `gen_server:call` plus a monitor on the executor. Killing the caller (an `interrupt`, the heap limit, a dropped socket) therefore cannot stop the job part-way; at most it drops the reply.
- **Author and warnings are arguments and results**, not process-dictionary reads (below).
- **Recovery journal.** Before step 2 the executor records `{Class, Module, BinaryMd5, NewSources, MethodInfo}`. If the job dies without finishing (a crash, an exit signal from outside), the executor applies the roll-forward rule below. When the job finishes, the entry is dropped.

```beamtalk
// REPL: the author is the session's; it is passed to the executor, not read from the worker
Foo >> doubled => self.v * 2
// => Foo>>doubled
```

#### What disappears, what stays

| Today | With the executor |
|---|---|
| `with_class`, `with_classes`, `with_available`, `with_discovered`, `with_discovered_payload` | gone: one `run/2`. The "discover the key set under the lock and widen until stable" loop exists only because the key set must be known before the lock is taken; with one writer there is no key set to get wrong |
| `with_free/3` shared mode and `{class_lock_shared_holder, …}` | gone: sibling `ClassBuilder` registrations simply queue (see the 5 s question below) |
| `{class_lock_order, …}` and the canonical-order rule | gone: there is only one lock |
| `{class_lock_busy, Key}` as an ordering refusal | gone. It is replaced by one backstop, `edit_queue_timeout`, for a caller with a deadline, and for the unavoidable case in "Re-entrant edits" |
| the lock server forgetting every lock on restart | gone: the executor's queue is its own state, and its journal is replayed in `init/1` |
| `beamtalk_repl_loader_support:with_module_classes_locked/2,3` and its busy-callback plumbing | gone from every entry point |

What the new single place must keep is the property the locks were added for (BT-5415, BT-5724, BT-5743): a read of stored source, the compile and the load are one critical section, so concurrent saves neither fail with `not_purged` nor drop each other's method.

#### The ClassBuilder 5 s deadline (`no_wait` / `{deadline, Ms}`)

A `ClassBuilder` registration runs inside the builder actor's 5-second call (`beamtalk_class_builder:register_locked/4`, BT-5844). It must not wait behind a long edit. The executor keeps one non-waiting mode: `wait => no_wait` answers `{error, #beamtalk_error{kind = load_error}}` ("Class X is being changed by another edit, try again") when the executor is busy, and `{deadline, Ms}` does the same after waiting that long. This is the old `with_free/2` semantics for exactly the callers that have a deadline. What does go away is the shared superclass hold (BT-5858): two registrations of subclasses of one superclass no longer need to share a key, because they no longer contend on keys. They contend only on the single queue, and a registration is short.

The cost: a registration can now be refused while an unrelated class's edit is running, where today it is refused only when its own class or superclass is locked. Per BT-5844's own rationale the refusal is "nothing changed, try again", and registrations are rare compared to method saves. The owner should confirm this is acceptable (it is part of reserved decision 1).

#### Re-entrant edits

Today re-entry is by process identity: a process that holds a key may take it again (`held/0`). The executor keeps the same rule at job granularity: code running in a job that calls `run/2` runs the nested `Fun` inline (the executor answers `current_job() =:= self()`; it never blocks on the job, so the question is always answerable).

Two cases are not covered by identity:

1. **An edit issued from a class process.** Class methods run in the *caller*, not in a class gen_server (ADR 0153 and 0142), so `removeFromSystem` and `ClassBuilder` code reached from an eval or a request submit normally. Only process-bound selectors (`new`, `spawn`, `startLink`, …) run in the class gen_server; I did not audit whether any edit entry point is reachable from that list; that audit belongs to the first implementation issue.
2. **A job that synchronously calls a process that then submits an edit** (a job → class process → `run/2` cycle). This deadlocks with the single writer, and it deadlocks with the lock today too (a same-key wait has no cycle detection; only out-of-order keys are refused). The backstop is the deadline: every `run/2` from a process that is not the current job has a default `{deadline, 30_000}`, aligned with the compiler server's call budget, and fails with `edit_queue_timeout`. This is a safety net and not a design feature.

#### Atomic or recoverable? Recoverable, by roll-forward

An in-process install cannot be made atomic: `code:load_binary/3` has no undo (the previous binary becomes "old code" and a following load purges it), and the three stores (code server, class gen_server, `beamtalk_workspace_meta`) are separate processes. So:

1. **Prevent the common cause.** The job is not killable by an eval interrupt or the eval heap limit. This closes the reproduced window for every kill that targets the *caller*.
2. **Recover from the rest by rolling forward.** If the job dies before it finished (crash, a `kill` from an unrelated place), the executor reads its journal entry and:
   - if `code:module_md5(Module)` equals the journaled md5, the new code is live: activate if needed, store the journaled merged source, emit the ChangeLog entry (best effort, as today);
   - otherwise nothing took effect, and old code and old source are consistent: drop the entry.
3. A node crash needs no rule: loaded code is gone with the node and the stored source is rebuilt from the project files on the next load. (Verify in the first implementation issue that `metadata.json` is not trusted over disk after a crash.)

Roll-forward over roll-back because the code is already live and running actors may hold references to its closures (the existing comment in `load_recompiled_method/8` makes the same argument for autoflush).

The rule needs `activate_module/2` to be idempotent for a module that is loaded and registered already. That is not verified here and is a precondition for the first implementation issue.

Alternative considered: write the journal entry to disk. Not recommended: the failure being fixed is an in-process kill, which a process-level journal covers, and a node crash needs no recovery by the argument above.

#### Author stamp and ChangeLog warnings, explicit

Today the author reaches ChangeLog recording through the **caller's** process dictionary: `beamtalk_repl_ops_edit:with_author/2` puts `'$beamtalk_author'` / `'$beamtalk_author_kind'` around an op, `beamtalk_refactor_support:current_author_context/0` reads them, falling back to `beamtalk_session_meta` and then `repl`/`human`. ChangeLog warnings for primitives travel the other way, through `'$beamtalk_changelog_warnings'` / `'$beamtalk_changelog_eval'` in the eval process. A job running in the executor's process tree cannot see either.

- **Author:** read once, in the *submitting* process (the one place its dictionary is the right source), and passed in `Edit.author`. The install functions already take `Author, AuthorKind` explicitly (`install_method/8,9` and `MethodInfo`); only the primitives that reach `current_author_context/0` need the new argument.
- **Warnings:** returned in `run/2`'s reply. The eval-side queue (`with_changelog_warnings/1`) stays, but only as the eval worker's own delivery to its own reply; nothing outside that process reads or writes it.
- A lint added with the change (`just lint-banned-patterns`) should fail on a new `erlang:get('$beamtalk_author'` or `'$beamtalk_changelog_` read outside the submitting-side helper.

### Part B: per-request jobs

Every request on a socket becomes a job process, supervised per connection, registered under the request `id` (per session, since `interrupt` can arrive on another connection):

```json
{"op": "flush",     "id": "msg-021"}
{"op": "interrupt", "id": "msg-022", "target": "msg-021"}
```

- `interrupt {target}` kills the **request job**. If that job is waiting on the executor, the executor's job continues (Part A) and the edit lands; if it is executing its own work (a test run, `load-project` compile), the work stops.
- The WebSocket process only decodes, routes and writes frames. It never runs an op, so it can push and cancel at any time. This also removes the BT-5906 shape (a slow op in the socket process) for every op.
- `cancel-tests` becomes an alias that resolves its `run` id to a job. `beamtalk_repl_test_runs` already registers each run's process under its id, which is exactly a job registry for one op family; the work is generalising it, not inventing it. `beamtalk_repl_test_stops` (stop-before-start across connections, BT-5826) stays until every client that sends `cancel-tests` from outside the run's connection has moved to `interrupt`.
- Evals still serialise per session (the BT-5768 queue). Jobs do not change that; they change that *other* ops no longer block behind a socket.

#### Wire-visible changes

This is the list the issue's acceptance criteria ask for. "Compat rule" is the constraint that keeps current clients working.

| # | Change | Who is affected | Compat rule |
|---|---|---|---|
| W1 | A connection may have several requests in flight; responses may arrive in a different order than requests. | VS Code (`workspaceClient.ts` correlates by `id` in `pending: Map<string, PendingRequest>`) is safe. The MCP client is **not** id-matching: `send_once_with_timeout` holds the socket mutex and returns the first frame that has a `status` field. The CLI REPL and LiveView facade need checking. | The server serialises a connection's requests unless the client opts in (a capability sent in `auth`/`describe`, default off). A client that never has two requests in flight sees identical behaviour. |
| W2 | Streamed output (`out` frames, Transcript) must carry the request `id` of the job that produced it, not rely on "the pending eval". Today `encode_out(Chunk, Msg, <<"out">>)` tags the frame from the one pending message. | VS Code, CLI | Frames already carry `id` for `eval`; extend to every streaming op; no change for clients with one request in flight. |
| W3 | `interrupt {target}` is accepted for any op with an `id`, not only evals. An interrupted non-eval op answers the same `interrupted` error eval answers. | all clients | Additive. Untargeted `interrupt` keeps its present meaning (the session's running eval). |
| W4 | `cancel-tests` kept as an alias of `interrupt` for a run id; its replies (`ok`, `stop_not_recorded`) unchanged. | LiveView Tests pane Stop | Unchanged on the wire; deprecation is a later step. |
| W5 | `eval_busy`: today a second concurrent `eval` on one socket is refused (`handle_eval_async/3` with `pending_eval =/= undefined`; the shell also refuses with `eval_busy` when the session is not joined). With jobs the socket-level refusal goes away but the session-level rule remains. | VS Code, CLI | Keep `eval_busy` for an un-joined session exactly as today. Remove only the transport-level refusal, and only for clients that opted in under W1. |
| W6 | An `interrupt` that lands while an edit is in the executor: the request answers `interrupted`, the edit **may still land**. New optional field `details.edit_in_flight: true` on that error. | VS Code, MCP (they show the error text) | Additive field. The owner must accept the semantics (reserved decision 2). |
| W7 | A refused edit (`edit_queue_timeout`, `class_busy`) is the same structured error shape as today's `class_lock_busy` reply. Refusals become rarer; no client change. | all | Same `#beamtalk_error{kind = load_error}` shape. |
| W8 | `describe` advertises the W1 opt-in. | all | Additive. |

#### Surface-parity impact (`docs/development/surface-parity.md`)

Operations not marked `surface-specific` must produce equivalent output across surfaces. When implemented:

- `interrupt` row (line ~267): target now applies to any op, still out-of-band by definition.
- `cancel-tests` row (line ~348): becomes "alias of `interrupt` for a run id"; the sentence "the WebSocket transport serves a connection's requests one at a time, so a stop on the same connection waits behind the run" is deleted for opted-in clients.
- `repl-join` row (line ~346): `eval_busy` wording (W5).
- A new row for the W1 capability.
- `docs/repl-protocol.md` (`interrupt`, `cancel-tests`, framing) and `docs/internal/repl-internals.md` (session state, evaluation flow) are updated in the same PRs as the behaviour.

No surface gets a new op, so the CLI/REPL/MCP/LSP parity matrix has no new row except the capability.

### Session state: derive, do not copy

The issue asks whether per-session `module_tracker` and `loaded_modules` can come from `beamtalk_workspace_meta`.

- `loaded_modules` (`beamtalk_repl_state:get_loaded_modules/1`) has **one reader**: `beamtalk_repl_loader_support:maybe_add_loaded_module/2`, which uses it to avoid adding a module twice. Nothing else reads it. `beamtalk_workspace_meta:loaded_modules/0` already holds the same fact for the whole workspace, written by `beamtalk_repl_loader_activate` (`register_module/2`, with the source path). It can be deleted from the session.
- `module_tracker` (`beamtalk_repl_modules`: name, source file, load time, actor count) has **one reader**: the `list-classes` op (`beamtalk_repl_ops_dev:list_classes_session_tracker/1`, for `source_file` and `actor_count`), which already falls back to an empty tracker when there is no session. The source file is in `workspace_meta`'s `loaded_modules`; the actor count is a registry lookup. `load_time` would have to be recorded in `workspace_meta` or dropped from the display. The `unload_module` handler also edits the tracker.

So: yes. Session state becomes bindings, the alias table and the eval counter, and the shell no longer needs pending queues for modules (`pending_module_removals`). A `load_file` during an eval then cannot be lost, because it no longer writes session state. Bindings still need the existing `pending_mutations` path or a move into the worker's reply; that is a smaller follow-up and not required for A or B.

### Should the compiler port own the class hierarchy?

**Recommendation: a separate ADR; this one only keeps the door open.** What the code shows:

- An install builds two whole-world indexes per request: `build_class_superclass_index/0` folds the hierarchy table; `build_class_module_index/0` does two `gen_server:call`s per loaded class (`class_name`, `module_name`) for every class pid. Both are rebuilt for every method save (`install_method_with_source/10`, `precheck_method_with_source/5`).
- A delta channel already exists for part of the data: registering a class casts its metadata to `beamtalk_compiler_server` (ADR 0050 Phase 4, relied on by the comment in `load_recompiled_method/8`). The compiler's ambient `classes` map is that state.
- The cost is O(loaded classes) calls per edit. With a single writer it is paid inside the one critical section, so it matters more, not less, after Part A. That is a reason to schedule the follow-up soon; it is not a reason to bundle it.

Part A makes it easier: the executor is the single place that builds the indexes, so replacing "build and send the whole world" by "send a delta since generation N" is a change in one module.

### REPL / operator view

```
> Foo >> doubled => self.v * 2        "Ctrl-C lands inside the install"
Interrupted
> Foo >> tripled => self.v * 3
Foo>>tripled
> Foo new respondsTo: #doubled
```

Today the last line can answer `false`: the first save's code was live, its source was never stored, and the second save compiled from the old stored source and dropped it (the reproduced sequence in the finding above). After Part A it answers `true`. The interrupted save reports `Interrupted`, and W6 adds `edit_in_flight` to that error.

## Prior Art

| System | What it does | What translates |
|---|---|---|
| **Squeak / Pharo** | Compile and install run in the process that accepted the edit; every accepted method's source is appended to the `.changes` file, which the image replays to recover edits after a crash | Recovery by replay of a durable record, not atomicity. The roll-forward journal is the in-process version of this |
| **Erlang/OTP code server** | `code:load_binary/3` is serialised through one process (`code_server`) | Single-writer for code load is already how BEAM works; per-class parallelism cannot exceed it |
| **Jupyter** | A separate control channel carries `interrupt_request` and shutdown so they are never queued behind the shell channel's execute requests | Cancellation must not share the path of the thing it cancels. Here: the WebSocket process stays free (Part B) |
| **LSP** | `$/cancelRequest` names a request by `id`; any in-flight request can be cancelled; the server may still finish and must reply | Exactly the semantics of `interrupt {target: id}` plus W6 |
| **Livebook / Elixir** | One runtime process evaluates cells in order; interrupt is a signal to that evaluator | Evals serialise per session (as here); edits are separate from evals |
| **Newspeak** | Classes live inside module objects rather than one global namespace, so there is no image-wide class table to lock | Little to adopt: Beamtalk keeps a global class registry, so edits still need one owner |

## User Impact

- **Newcomer (from Python/JS):** fewer "Class X is being changed by another edit" errors that read as their fault, and Ctrl-C works whatever they were doing. Downside: an interrupted save may still land (W6), which is surprising if they expect Ctrl-C to undo. Mitigation: the `Interrupted` message says when the edit was already committed.
- **Smalltalk developer:** the image is edited by one thing at a time, as in Squeak, and stored source and live code stay together. Downside: they lose per-class concurrency, which in practice they never had (compiler port and code server serialise). Mitigation: none needed beyond the measurements in the Context.
- **Erlang/Elixir developer:** one named, supervised process owns code installs and shows up in observer; `sys:get_state/1` on it shows the queue and journal. Jobs are plain supervised processes. Downside: a new singleton that every edit passes through; a bug or a stuck job there stalls all edits. Mitigation: per-job deadline and executor metrics (queue length, job age).
- **Operator:** a lock-server restart no longer silently drops mutual exclusion; the executor's journal is replayed. A slow edit blocks later edits visibly instead of failing them at random. Downside: the same slow edit now delays unrelated classes.
- **Tooling developer (VS Code, MCP, LSP):** W1 to W8 above. The one real risk is W1 for clients that assume one frame stream per socket (the MCP client does); the opt-in keeps them as they are.

## Steelman Analysis

### Option A: Single-writer executor + request jobs (recommended)

| Cohort | Strongest argument |
|---|---|
| Newcomer | "I pressed Ctrl-C and it stopped. I did not know I needed a second connection." |
| Smalltalk purist | "The image is one thing with one editor at a time. That is how Squeak is." |
| BEAM veteran | "A single process owning code load matches `code_server`; supervised workers, monitors, no hand-built lock manager." |
| Operator | "One queue I can look at, one journal I can replay, no lock state lost on a restart." |
| Language designer | "Deletes three exception kinds and a canonical-order proof, and the invariant becomes structural, not a convention." |

### Option B: Keep per-class locks; add only a guard (run the install section in an unkillable process)

| Cohort | Strongest argument |
|---|---|
| Newcomer | "It already mostly works; change as little as possible." |
| Smalltalk purist | "Edits of different classes are independent; do not serialise them for no reason." |
| BEAM veteran | "A narrow fix: spawn the critical section so a kill cannot split it. No new architecture." |
| Operator | "Smallest blast radius, easy to roll back." |
| Language designer | "Fixes the one reproduced bug; resist redesign without measured need." |

This is a real alternative and the cheapest. It fixes the divergence but not the lock zoo, the socket blocking or the five-place state. If the owner wants only the divergence fixed, Option B is the answer, and the executor's job-process-plus-journal is the same code either way.

### Option C: Per-class writer processes (one gen_server per class key)

| Cohort | Strongest argument |
|---|---|
| BEAM veteran | "Actor per resource is idiomatic; parallelism for free." |
| Language designer | "Classes are already processes; make edits a message to the class's own writer." |
| Operator | "Isolation: a stuck edit of one class does not stall the others." |

Rejected as a first step: multi-class edits (protocol fan-out, module with several classes, rename) still need cross-writer ordering, which is today's `class_lock_order` problem again. The compiler port and `code_server` serialise anyway, so the parallelism is not real.

### Tension points

- Operators and BEAM veterans prefer A; people optimising for minimal change prefer B. They agree on the first step of B (an unkillable install section), which is why it is the first phase.
- Smalltalkers will ask about per-class concurrency. The evidence says it is not available in practice (compiler port, code server); the owner may still weigh it differently (reserved decision 1).
- W6 (an interrupt does not undo an edit that has started) will surprise some users and please others (nobody wants half an edit).

## Alternatives Considered

### B: Guard only
As above. Not recommended because it leaves the problems the issue lists under "No single owner" and "Ops block the socket".

### C: Per-class writers
As above.

### D: Make the install atomic with a prepare/commit protocol across the three stores
Rejected. It needs an undo for `code:load_binary/3` that BEAM does not offer (old code is purged by the next load), and adds a coordinator that is the executor anyway.

### E: Roll back instead of roll forward
Rejected. The new code is live and may be referenced by running actors; rolling back would reload the old binary under actors that may already hold new closures.

### F: Move every op into the shell gen_server
Rejected. The shell is the session's mailbox; running ops there reproduces the socket-blocking problem one level down and makes `interrupt` as hard as it is for the WebSocket process.

## Consequences

### Positive
- The reproduced divergence cannot be caused by an eval interrupt or the heap limit, and a crash inside an install is repaired.
- The lock module's seven modes and three raise-outcomes reduce to one entry point and one backstop error.
- Any op can be cancelled through one mechanism; no second connection is needed for non-eval ops once clients move.
- Session state loses `loaded_modules` and `module_tracker` and the module pending queue.

### Negative
- Edits of different classes no longer run side by side. Measured benefit today is small (compiler port and code server serialise), but it is not zero, and long recheck/autoflush work inside the critical section would stall everyone. The post-commit steps (autoflush, recheck) should leave the critical section; that needs care because the recheck depends on the compiler's ambient cache being current (see the ordering comment in `load_recompiled_method/8`).
- A `ClassBuilder` registration can be refused when any edit is running.
- W6: an interrupted edit may still land.
- New moving parts: the executor, its journal, and (Part B) a job registry. Each needs tests and a place in the supervision tree.

### Neutral
- `beamtalk_repl_test_stops` stays for a while.
- Wire protocol keeps one-request-at-a-time unless a client opts in.

## Implementation

Phased, each phase shippable alone. `/plan-adr` cuts the issues after acceptance; no implementation happens under BT-5917. Effort is S/M/L/XL as in the issue labels.

| # | Phase | Effort | Components | Tests that change |
|---|---|---|---|---|
| 1 | **Unkillable install section.** Run load → activate → store → ChangeLog in a process not linked to the caller. Fixes BT-5923 for interrupt and heap-limit kills; this is also Option B in full. The napkin step: it proves the core assumption (a job outside the caller's reach) before any queue exists. | M | `beamtalk_repl_loader_methods`, `_loader_support`, `_loader`, `_loader_reload`, `_loader_newclass`, `_loader_rewrite` | `t_kill_mid_install_diverges` flips to asserting consistency; one kill-point test per `store_class_source` call site |
| 2 | **Executor + journal + roll-forward.** One `run/2`; migrate entry points one at a time (method save/remove, file load, reload, protocol install and fan-out, rename/rewrite, `removeFromSystem`, `ClassBuilder`), deleting lock modes as their last caller goes. Includes the process-bound-selector audit and the `activate_module/2` idempotency check. | XL | new `beamtalk_workspace_edit_executor`, `beamtalk_workspace_class_lock` (shrinks, then goes), `beamtalk_workspace_callback(_impl)`, `beamtalk_class_builder`, `beamtalk_behaviour_intrinsics` | the BT-5415/5724/5743/5844/5850/5858 race tests (`beamtalk_repl_loader_tests`, `beamtalk_class_builder_*`) are re-pointed at the executor; new journal-replay and crash-in-job tests; a generated interleaving corpus over the lock-mode scenarios they covered |
| 3 | **Explicit author and warnings.** Remove the pdict reads; add the banned-pattern lint. | M | `beamtalk_refactor_support`, `beamtalk_repl_ops_edit`, `scripts/ci/lint-banned-patterns.sh` | author/ChangeLog tests in `beamtalk_repl_ops_edit_tests` |
| 4 | **Derive session module state** from `beamtalk_workspace_meta`. | M | `beamtalk_repl_state`, `_repl_modules`, `_repl_shell`, `_repl_ops_dev`, `_workspace_meta` | `beamtalk_repl_state_tests`, `beamtalk_repl_modules_tests`, list-classes tests |
| 5 | **Jobs (Part B).** Registry, `interrupt {target}` for any op, W1 opt-in, W2 id-tagged frames; migrate `cancel-tests` to the registry; update the docs and the VS Code, MCP, CLI and LiveView clients. | XL | `beamtalk_ws_handler`, `beamtalk_repl_ops*`, `beamtalk_repl_shell`, `beamtalk_repl_test_runs/_stops`, clients | `just test-repl-protocol`, the op-payload fixture, VS Code vitest, MCP tests |
| 6 | **Separate ADR** for compiler-port delta sync. | n/a | n/a | n/a |

Single sources of truth touched: the lock key normalisation (`beamtalk_workspace_class_lock:key/1`, `normalize_class_source_key/1`) moves into the executor rather than being copied; the wire-visible fields (W1 to W8) go into the existing op-payload fixture (`beamtalk_repl_op_payload_examples`, `crates/beamtalk-repl-protocol/tests/op_payloads.rs`), which is the conformance mechanism across Erlang, Rust and TypeScript.

### Open questions for the first implementation issue
- Is `activate_module/2` safe to repeat for an already-registered module (roll-forward precondition)?
- Which entry points are reachable from a process-bound class selector (re-entrancy case 1)?
- Does `clear_bindings` / `load_file` during an eval get overwritten when the worker returns? (Read from `handle_call(clear_bindings, …)` and `handle_info({eval_result, …})`; not reproduced. If it reproduces, it is a separate bug and Part A/B does not fix `clear_bindings`.)
- What `describe`/`auth` field carries the W1 opt-in?
- The issue cites "ADR 0152 and follow-ups". ADR 0152 (Remove Cross-File Extension Methods) bears on which `Class >> sel` forms the REPL accepts, not on the install sequence, so this ADR does not change it. The ADRs that bear on edits and sessions are 0081 (session object, amended by BT-5733 and BT-5768), 0129 (class-side facades), 0153 and 0142 (blocks into class methods), 0082 (ChangeLog), 0105 (signature capture and recheck).

## Decisions reserved to the owner

The issue lists these under "Why needs-spec". This ADR gives a default and no more.

1. **Trade per-class parallel edits for a single writer?** Default recommended: yes, with the evidence above. Alternatives: B (guard only) or C (per-class writers).
2. **May protocol-visible ordering change?** Default recommended: not for existing clients (W1 is opt-in); W6 (an interrupted edit may still land) is a semantic choice the owner should accept or replace with "interrupt waits for the edit to finish".

## Migration Path

No Beamtalk source changes. Wire compatibility is by opt-in (W1) and additive fields (W3, W6, W8); a client that never has two requests in flight sees no difference. Internal callers of the lock API (`with_class`, `with_classes`, `with_available`, `with_free`, `with_discovered*`, `with_module_classes_locked`) migrate to `run/2` during phase 2; each mode is deleted when its last caller goes, so no step needs a flag day. The `beamtalk_workspace_callback` behaviour (`with_class_edit_lock`, `with_free_class_edit_lock`) is a runtime-to-workspace contract and keeps its callbacks until the runtime callers are moved.

## References
- Related issues: BT-5917, BT-5923 (the reproduced bug), BT-5906 (#6167), BT-5415, BT-5724, BT-5743, BT-5844, BT-5850, BT-5858, BT-5728, BT-5826, BT-5768
- Related ADRs: 0081 (session object), 0082 (ChangeLog), 0105 (signature generations and recheck), 0129 (class-side facades), 0142 and 0153 (blocks into class methods)
- Code: `runtime/apps/beamtalk_workspace/src/beamtalk_workspace_class_lock.erl`, `beamtalk_repl_loader_methods.erl`, `beamtalk_repl_loader_support.erl`, `beamtalk_repl_shell.erl`, `beamtalk_ws_handler.erl`, `beamtalk_repl_test_runs.erl`, `beamtalk_repl_test_stops.erl`, `beamtalk_repl_modules.erl`; `runtime/apps/beamtalk_runtime/src/beamtalk_class_builder.erl`, `beamtalk_refactor_support.erl`; `runtime/apps/beamtalk_compiler/src/beamtalk_compiler_server.erl`
- Documentation: `docs/repl-protocol.md` (`interrupt`, `cancel-tests`), `docs/internal/repl-internals.md`, `docs/development/surface-parity.md`
