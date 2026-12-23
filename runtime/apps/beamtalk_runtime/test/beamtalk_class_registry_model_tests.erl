%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%% **DDD Context:** Object System Context

-module(beamtalk_class_registry_model_tests).

-moduledoc """
The class registry model (ADR 0162, decision 2; BT-6425): a state-machine model
of what the class registry and the class row answer while a class is defined,
redefined, renamed, removed and sent to, and while its process, the registrar and
its constructor owner are killed (ADR 0167 stage 2, BT-6711).

It is a `proper_statem` callback module that builds every generator through
`beamtalk_test_model` and so includes no PropEr header.

## State

A map from class name to the class's own instance selectors, for every class that
exists, plus bookkeeping the postconditions need (`kills`, `stale`, and `handles`: the
class objects a `resolve` returned, each with the name it holds).
The pool is small on purpose: five names (two with a backing stub module, three
without) and three selectors. Collisions are where the bugs are.

## Commands

| Command | Runtime call |
|---|---|
| `define/2`, `redefine/2` | `beamtalk_class_registrar:register/2`, as a module's load and `ClassBuilder` do; `update_class/2` |
| `define_killed/2` | `register/2` with the class process killed after its row is published and before the define has answered (a hook on `beamtalk_class_publish:register_xref/2`), alone on its name. The define answers `ok`, and the class has crashed: a `define/2`, then a `kill/1`. A name that is there is only updated |
| `remove/1` | the runtime's removal order: `beamtalk_class_monitor:unwatch/1`, then a stop of the class process |
| `kill/1` | `beamtalk_test_proc:kill_and_wait/1` on the class process; the pull-request form then waits until the class is live again or its row is gone |
| `exhaust/1` | kills a backed class, waiting for each restart, until a kill is not restarted: the restart limit is spent and the class is **down** (BT-6442) |
| `recover/1` | `beamtalk_class_registry:recover_class/1`: `ok`, `not_registered`, or `down` |
| `lookup/1`, `responds/2`, `method_at/2` | readers that take the class **name** and resolve it themselves (`ensure_class/1`, `classCanUnderstandFromName/2`, `>>`): one command each |
| `rename/2` | `beamtalk_object_class:rename/2`: the class at one name takes another; the old name then answers `undefined`, a held class object fails as the old name does, and a read already under way follows the move (BT-6486, BT-6712) |
| `resolve/1`, then `class_methods/1`, `class_local_methods/1`, `class_includes/2` | readers that take a class **object**, which stands for its name: resolve, then use, with a kill or removal allowed between the two (BT-6432) |
| `send/3` | a message sent to the class by the normal dispatch path, `dynamic` (`beamtalk_message_dispatch:send/3`) or `static` (a compiled class-literal send: the static-call map, else `static_call_target/4`, else dynamic); BT-6441 |
| `send_held/2`, `construct_held/1` | a message, and a constructor, sent to a class object from an earlier `resolve`, with a kill, removal, redefinition or rename allowed between the two: answered by the class that has the object's name now, also after a rename (ADR 0167 §2, BT-6712) |
| `patch/2` | an ADR 0084 live patch: a runtime fun shadows a compiled class-side method of a backed class (`beamtalk_test_class_row:install_class_fun/3`) |
| `row/1` | reads of the class's row, 50 in a row (`beamtalk_class_metadata:snapshot/1`), with nothing resolved or restarted: `{row, Sels, Doc}`, or `torn` when its columns do not come from one write |
| `set_doc/1` | `beamtalk_class_registrar:set_doc/2`, an edit of the row that is not a definition |
| `kill_registrar/0` | kills the registrar, whatever it is doing; its supervisor starts the next one |
| `define_interrupted/3`, `rename_interrupted/3` | the write, with the registrar killed right before or right after the new row is there |
| `construct/1`, then `read_made/1` | a constructor that makes an ETS table, sent by the normal dispatch path, so it runs in the class's constructor owner; then a read of that table |
| `kill_owner/1` | kills the constructor owner of the class |

## The registrar (ADR 0167 §1, BT-6711)

Every write of a class is one request to `beamtalk_class_registrar`. The model checks:

* **No torn row.** The pool's definitions say the same thing in several columns of the row
  (selectors of both sides, fields, doc, `info/2`), and `row/1` compares them. One insert per
  write means that no reader sees two definitions mixed.
* **A write in flight when the registrar dies completes or answers a structured error.** A command
  whose write answered `registrar_down` looks at whether the write has taken effect (`has_effect/1`)
  and makes it again if not, as the registrar's module doc tells a caller to. Any other answer
  or exit fails the case.
* **The next registrar repairs what the last one left.** `define_interrupted/3` and
  `rename_interrupted/3` leave a class without its monitor watch, or a rename half done. The
  commands that follow must see the finished state, and `nothing_left/0` fails a case that leaves
  a process, a rename record, an owner or a table behind once every class is removed.

## The constructor owner (ADR 0167 §4, BT-6711)

`construct/1` answers `{made, Table, Key}` (or that the owner was killed under it), never a value made
outside an owner. `read_made/1` must find the table with its key for as long as the class it was made
by exists, under whatever name, **also after `kill_owner/1`**: the owner has given it the ETS heir.
Once the class is removed the table is gone.

## What is not checked, or read again (BT-6711)

Races that ordinary use reaches were fixed in the runtime. Windows that need a process killed at an
exact moment are noted at the code that steps around them (search for `BT-6711`):

* a class and the registrar that crash together: until the next registrar is there, a look-up
  finds nothing (`asked/1`), and afterwards it is a look-up that restarts the class, not always the
  monitor (`is_restarted/3`);
* a registrar killed between starting the process of a crash restart and writing its row
  (`stop_class/1`);
* a class killed again in the middle of its restart, while a send holds the new process
  (`unless_killed_twice/2`, BT-6714);
* a class that crashes while it is being removed (`after_removal/2`);
* a held class object of a class that was renamed, has no module and crashed (`await_crash_removal/1`).

Not modelled: a registrar killed after the row of a define or a removal leaves the compiler server,
the xref index and the `ClassAdded` / `ClassRemoved` announcement untold until the write is made
again (the module doc of `beamtalk_class_registrar`).

## A held class object is sent to (ADR 0167 §2, BT-6712)

A class object is its tag and name. `send_held/2` and `construct_held/1` take one that an earlier
`resolve` answered and expect what a send to a class of that name gets (`sent_name/2`): the class
that has the name now, else `class_not_found`. A send does not follow a rename, so after
`D renameTo: #E` an object held as `D` fails until a class `D` is defined again. (The functions
behind the held readers do follow the record: `held_name/2`.)

## A send to a class that moves on

Finding the class and sending to it are two steps. From the second on the message is on its way to
that class, and the class answers with the definition it has when it gets there. So a send to `D`
that overlaps `D renameTo: #E` *and* a redefinition of `E` may be answered by the new `E`, an answer
`D` never had. It was so before class objects lost their pid (the same case fails on the build
before BT-6712). `send/3`, `construct/1`, `send_held/2` and `construct_held/1` answer `moved_on`
then, which only the parallel property accepts: the name had a class of its own at the start, and
the rename record leads from it to another name *and* another definition at the end. After a rename
alone the answer is judged as any other.

The model catches these mutations (each run to a failing property): a new registrar that repairs
nothing and a constructor's table without the heir (both properties, within 250 cases); two row
inserts instead of one and a doc edit made outside the registrar (the parallel property, within some
thousand cases). A delete of the row that ignores the owner's pid is **not** caught: no command
removes a class on behalf of a process that lost it. `late_removal` in
`beamtalk_class_registrar_tests` fails on it.

## Superclass edges (BT-6437)

The classes form one chain, `BT0162RegB -> BT0162RegC -> BT0162RegA` (`?EDGES`), so
`responds/2` (`classCanUnderstandFromName/2`), `method_at/2` (`>>`) and `class_methods/1`
(`allMethods`) each read across up to three classes, one step per class. The sequential
form checks them against the state exactly. A read that spans classes is linearizable per
step, not a snapshot (ADR 0162, BT-6426): while a parallel run is judged
(`beamtalk_test_model:concurrent/0`) a `true` also passes when some class on the chain held
the selector at any point of the case, and a `false` when every class on the chain lacked it
at some point (`hist` in the state). A walk that skips an ancestor fails the exact check.

## Dispatch is a reader (BT-6441)

The `persistent_term` shadow flags, the static-call maps and the derived cache have no model of
their own (ADR 0162, "Not modelled"): they are caches of the class row, and a stale one shows as a
wrong answer to a send. `send/3` makes that visible. Its postcondition is the class's
answer now: the method the class currently holds (a backed class's compiled `class_<sel>/1`, an
unbacked class's runtime fun, or a `patch/2` fun that shadows the compiled one), else
`does_not_understand`, else `class_not_found`. A removed, replaced or shadowed method must not
run once the call that removed it has returned. The same linearizability rule as the other readers
applies, and the nightly form also accepts the killed incarnation's answer (`stale`), of the
receiver or of any class on its chain: `kill/1` returns at the `'DOWN'`, before the monitor has
removed a module-less class's row and funs (BT-6488).

The model catches these mutations of `beamtalk_class_shadow_flags` (each run to a failing sequential
and parallel property): the static-call map is never erased (`erase_static_calls/1`); the derived
flag and static map are never erased by a write (`erase_direct_flag/1`); the `runtime_fun` raw
flag is never raised (`set/3`). Skipping `invalidate/1` alone is **not** caught: `set/3`,
`delete_if_owner/2` and the class monitor's `'DOWN'` erase the same keys, so a reload's
`invalidate/1` is redundant for every answer the model can observe.

## Rename (BT-6486)

`rename/2` moves a class between two names of the **free** pool, `BT0162RegD` and `BT0162RegE`:
no module, no superclass edge, so a rename changes nothing but the name. It needs a class that
has used none of its restart budget and a target that holds no class. A held class object keeps
the name it was resolved under and follows the rename record (`renames` in the state, the model
of `beamtalk_class_renames`): its held name first, when a class holds it, else the record, hop
by hop, and nothing when the chain ends at no class. A `define` of the old name that overlaps
the rename answers after it (BT-6520): the registrar runs one change at a time. A `define` of a name drops the record
that leaves it; a `remove` drops the records that lead to it (`forget_renames_to/1`), and so
does a `kill` of a module-less class, which the kill removes (BT-6559): a held class object
whose class was renamed and then killed while module-less reads as not found. The
old name answers `undefined`, `false` and `[]` until another class takes it.

## Forms

`kill/1` has two forms (decision 4). The pull-request form (the fixture of the
sequential `_test_`) waits until the class is a live process again or its row is
gone. The nightly form (the soak) returns at the `'DOWN'`, so the commands that
follow run inside the recovery window. A reader that holds a class object may then
still see the row of the killed incarnation, which `stale` in the state allows.

## The restart limit: `down` is a third state (BT-6442, BT-6490, ADR 0162 amendment)

A class whose restart limit is spent has a row and no process. It **exists but is
unavailable**: neither absent nor live. The rule (BT-6490):

* A name resolver (`lookup/1`, `resolve/1`) answers `undefined`: the class has no process.
* `recover_class/1` answers the restart-limit error (`down`), not `not_registered`, and
  `update_class/2` answers `class_unavailable` with that reason (`redefine`).
* Every other read or send that reaches the class raises the typed restart-limit error
  (`beamtalk_class_restart_limit:limit_error/1`, the one `removeFromSystem` raises, see
  `is_limit_error/1`; `down` in the model): the by-name readers (`responds`, `method_at`), a
  held class object's readers (`allMethods`, `classLocalMethods`, `classIncludesSelector`) and
  a send to the class.
* A walk up the superclass chain that **reaches** a down class raises the same error: a read
  whose answer is decided before the walk gets there is unaffected (a subclass that holds the
  selector answers it). A class whose restarts are spent does not keep serving through its
  subclasses, so a send never runs the down superclass's compiled class method.
* `{ok, []}` or `false` for a down class is a runtime bug.

The model keeps `live/1` (the classes with a process, for the name resolvers) and `view/1`
(`classes` with each down class as `down`, for the readers). The limit is `beamtalk_class_restart_limit:limit/0` (3 restarts in 30 s,
`class_restart_limit` in the `beamtalk_runtime` application environment); one case never
runs longer than the window, so the model does not expire it. The window is exercised by
`down_ends_when_the_window_passes_test_/0`, which shrinks it with
`beamtalk_test_boot:with_app_env/4`.

`exhaust/1` is the only way into `down`, and a class that is down stays down until the case
ends, or until it is defined or removed. A `define` of it revives it with a fresh restart
budget (BT-6471), and a `remove` of it clears the restart history (BT-6470), so both are
generated for a down class; the model clears `down` and the kill count. `update_class/2` of
it keeps answering `class_unavailable` (`redefine`). `exhaust/1` needs a class that has used none of its budget, so the model
knows exactly where the limit is.

## A held class object follows its name (BT-6439)

A class object stands for its class name (BT-6432), not for a process or a generation.
After `resolve`, `remove` and a `define` of the same name with other selectors, the old
object reads the **new** class; between the remove and the define it answers `[]` or
`false`; it never exits. This is deliberate (it matches Erlang registered names and the
by-name remote references of ADR 0126, and differs from Pharo and Squeak, which keep an
obsolete class alive for its holders). Identity by process or by generation would be a
contract change: it must fail `held_object_follows_name_test_/0` and the postconditions of
`held/5`. The generated cases, sequential and parallel, cover the sequence too.
""".

-include("beamtalk.hrl").
-include_lib("eunit/include/eunit.hrl").

-export([
    initial_state/0,
    command/1,
    precondition/2,
    next_state/3,
    postcondition/3,
    reset/0,
    around_case/1,
    real_time_order/0,
    pull_request_enabled/0,
    setup/1,
    teardown/1
]).
-export([
    exhaust/1,
    send/3,
    patch/2,
    recover/1,
    define/2,
    define_killed/2,
    redefine/2,
    rename/2,
    remove/1,
    kill/1,
    lookup/1,
    responds/2,
    method_at/2,
    resolve/1,
    class_methods/1,
    class_local_methods/1,
    class_includes/2,
    send_held/2,
    construct_held/1,
    row/1,
    set_doc/1,
    kill_registrar/0,
    define_interrupted/3,
    rename_interrupted/3,
    construct/1,
    kill_owner/1,
    read_made/1
]).
%% The constructor of the stub modules, and the supervisor of the fixture's registrar.
-export([make/0, init/1]).

-define(M, beamtalk_test_model).
-define(NAMES, ['BT0162RegA', 'BT0162RegB', 'BT0162RegC', 'BT0162RegD', 'BT0162RegE']).
%% The free pool (BT-6486): no module and no superclass edge, so a rename changes only the name.
-define(FREE, ['BT0162RegD', 'BT0162RegE']).
-define(SELS, [alpha, beta, gamma]).
%% The two backed classes and the selectors their module compiles in.
-define(MODS, #{'BT0162RegA' => bt0162_reg_a, 'BT0162RegB' => bt0162_reg_b}).
-define(COMPILED, #{'BT0162RegA' => [alpha], 'BT0162RegB' => [beta, gamma]}).
%% The superclass edges (BT-6437), fixed for the whole run: B inherits from C and C from A,
%% a three-level chain B -> C -> A. C has no module, so `define`/`redefine` change what the
%% middle of the chain holds; A and B are backed, so a kill leaves them with their compiled
%% selectors and a removal takes them out.
-define(EDGES, #{'BT0162RegB' => 'BT0162RegC', 'BT0162RegC' => 'BT0162RegA'}).
-define(FORM_KEY, {?MODULE, form}).
%% How often one `row/1` reads the row.
-define(ROW_READS, 50).
%% The constructor every pool class has. It is process-bound, so it runs in the class's
%% constructor owner (ADR 0167 §4), and makes a table of this name.
-define(CONSTRUCTOR, 'startLink:').
-define(MADE, bt0162_made).
%% What the hooks in `setup/1` have seen, and the registrar kills that are armed.
-define(EFFECTS, bt0162_effects).
%% A static call site's key names the class's module and the compiled class function.
-define(STATIC_NO_MODULE, bt0162_reg_none).
%% Decision 2: at most two kills of one class per case, under the restart limit of three.
-define(MAX_KILLS, 2).

%%% ===========================================================================
%%% EUnit
%%% ===========================================================================

%% BT-6508 (seed `101,102,103`, case 787; ADR 0162 decision 6, a fixture bug): nothing in
%% a test node created the removal marks (`beamtalk_class_removal`) the way
%% `beamtalk_runtime_app` does, so the first process that marked a class owned them. In a
%% parallel case that was a branch running `remove`, and when it exited every removal
%% generation went back to 0. A restart of a backed class that had read the old generation
%% then saw a removal (`changed_since/2`) and stopped the class it had started: a class
%% defined and then killed was gone. `beamtalk_test_boot:registry/0` now gives the marks an
%% owner that outlives the test. First in the module, so that in a fresh node no other test
%% has made the marks yet.
removal_marks_outlive_the_first_remover_test() ->
    Stop = beamtalk_test_boot:registry(),
    try
        Name = 'BT0162RegMarks',
        Before = beamtalk_class_removal:generation(Name),
        {Remover, Ref} = spawn_monitor(fun() ->
            ok = beamtalk_class_removal:mark(Name),
            ok = beamtalk_class_removal:unmark(Name)
        end),
        receive
            {'DOWN', Ref, process, Remover, normal} -> ok
        end,
        ?assertEqual(Before + 1, beamtalk_class_removal:generation(Name))
    after
        Stop()
    end.

%% BT-6516: the restart history is made lazily by the first restart. In a test node without the
%% runtime app that process owned it, and the history went when its branch exited: the next
%% `check/1` raised a raw `badarg` from `ets:select_delete/2`. In a release the app master owns it
%% and the heir adopts it. `registry/0` now gives it an owner that outlives the test.
restart_history_outlives_the_first_recorder_test() ->
    Stop = beamtalk_test_boot:registry(),
    try
        beamtalk_test_boot:with_app_env(
            beamtalk_runtime,
            class_restart_limit,
            #{max => 1, window_ms => 60000},
            fun() ->
                {Recorder, Ref} = spawn_monitor(fun() ->
                    ok = beamtalk_class_restart_limit:record('BT6516Hist')
                end),
                receive
                    {'DOWN', Ref, process, Recorder, normal} -> ok
                end,
                ?assertMatch(
                    {error, {restart_limit, 'BT6516Hist', 1, _}},
                    beamtalk_class_restart_limit:check('BT6516Hist')
                ),
                ok = beamtalk_class_restart_limit:forget('BT6516Hist')
            end
        )
    after
        Stop()
    end.

%% BT-6516: a table taken away under a caller is made again; it never reaches the caller as `badarg`.
restart_limit_survives_a_lost_table_test() ->
    Stop = beamtalk_test_boot:registry(),
    try
        drop_history_table(),
        ?assertEqual(ok, beamtalk_class_restart_limit:check('BT6516Lost')),
        drop_history_table(),
        ?assertEqual(ok, beamtalk_class_restart_limit:record('BT6516Lost')),
        ok = beamtalk_class_restart_limit:forget('BT6516Lost')
    after
        %% A test node without the app: the table is now owned by this short-lived process, so
        %% drop it and the next `registry/0` makes it again from a long-lived owner. Never drop an
        %% app-master-owned table.
        case ets:info(beamtalk_class_restart_history, owner) =:= self() of
            true -> drop_history_table();
            false -> ok
        end,
        Stop()
    end.

%% White-box: drops the restart-history table under a caller to pin the recreate-and-retry path (BT-6516)
drop_history_table() ->
    true = ets:delete(beamtalk_class_restart_history),
    ok.

%% 100 sequential cases, each from its own seed (decision 4). It runs in every EUnit job:
%% `pull_request_enabled/0` below turns it on (stage 1, phase 3).
sequential_test_() ->
    {setup, fun() -> setup(settled) end, fun teardown/1, fun() ->
        beamtalk_test_model:check(sequential, ?MODULE)
    end}.

%% A held class object follows its name across a remove and a define (BT-6439): the
%% contract, written out as one sequence. The generated cases reach the same sequence
%% (`resolve`, `remove`, `define`, then a held reader), sequentially and overlapping, and
%% judge it by `held/5`; this one fails by name if the contract changes.
held_object_follows_name_test_() ->
    {setup, fun() -> setup(settled) end, fun teardown/1, fun() ->
        around_case(fun held_object_follows_name/0)
    end}.

held_object_follows_name() ->
    %% The unbacked name, so that a definition decides the selectors.
    Name = 'BT0162RegC',
    ok = define(Name, [alpha]),
    Held = resolve(Name),
    ?assertNotEqual(undefined, Held),
    ?assertEqual({ok, [alpha]}, class_methods(Held)),
    ok = remove(Name),
    %% Between the remove and the define: nothing holds the name: the read raises
    %% the structured `class_not_found` (BT-6466), never a raw exit.
    ?assertEqual(class_not_found, class_methods(Held)),
    ?assertEqual(class_not_found, class_local_methods(Held)),
    ?assertEqual(class_not_found, class_includes(Held, alpha)),
    ok = define(Name, [beta, gamma]),
    %% The same object now reads the new class, not the removed one.
    ?assertEqual({ok, [beta, gamma]}, class_methods(Held)),
    ?assertEqual({ok, [beta, gamma]}, class_local_methods(Held)),
    ?assertEqual({ok, false}, class_includes(Held, alpha)),
    ?assertEqual({ok, true}, class_includes(Held, beta)).

%% BT-6559: a kill of a renamed module-less class removes the class and the rename record
%% that leads to it, so a held object that followed the rename answers `class_not_found`,
%% also after a define of the new name (seed `1797,811643,35787531`).
held_read_after_kill_of_a_renamed_module_less_class_test_() ->
    down_case(fun() ->
        ok = define('BT0162RegD', [alpha]),
        Held = resolve('BT0162RegD'),
        ok = rename('BT0162RegD', 'BT0162RegE'),
        ?assertEqual({ok, [alpha]}, class_methods(Held)),
        ok = kill('BT0162RegE'),
        ?assertEqual(class_not_found, class_methods(Held)),
        %% The record is gone, so a new class under E is not reached from the held D.
        ok = define('BT0162RegE', [beta, gamma]),
        ?assertEqual(class_not_found, class_includes(Held, alpha))
    end).

%% BT-6712: a send and a constructor do not follow the rename: an object held across it finds no
%% class until a new one has the old name. What was made before moved with the renamed class.
held_object_is_sent_to_across_a_rename_test_() ->
    down_case(fun() ->
        ok = define('BT0162RegD', [alpha]),
        Held = resolve('BT0162RegD'),
        Answered = {ran, fun_, free, [alpha]},
        ?assertEqual(Answered, send_held(Held, alpha)),
        Made = construct_held(Held),
        ok = rename('BT0162RegD', 'BT0162RegE'),
        ?assertEqual(class_not_found, send_held(Held, alpha)),
        ?assertEqual(class_not_found, construct_held(Held)),
        ?assertEqual(kept, read_made(Made)),
        ok = define('BT0162RegD', [beta]),
        ?assertEqual({ran, fun_, free, [beta]}, send_held(Held, beta)),
        ?assertEqual(does_not_understand, send_held(Held, alpha)),
        ok = remove('BT0162RegD'),
        ?assertEqual(class_not_found, send_held(Held, beta)),
        ?assertEqual(kept, read_made(Made)),
        ok = remove('BT0162RegE'),
        ?assertEqual(class_not_found, construct_held(Held)),
        ?assertEqual(gone, read_made(Made))
    end).

%% BT-6814: a module-less class that has crashed is gone, also before the monitor has removed
%% it. A class defined under its name is a new one: a class object that followed a rename to
%% the crashed class does not read it.
held_read_when_the_name_is_defined_before_the_removal_test_() ->
    down_case(fun() ->
        ok = define('BT0162RegD', [alpha]),
        Held = resolve('BT0162RegD'),
        ok = rename('BT0162RegD', 'BT0162RegE'),
        ?assertEqual({ok, [alpha]}, class_methods(Held)),
        ok = beamtalk_class_monitor:unwatch('BT0162RegE'),
        ok = beamtalk_test_proc:kill_and_wait(beamtalk_class_registry:whereis_class('BT0162RegE')),
        ok = define('BT0162RegE', [beta, gamma]),
        ?assertEqual(class_not_found, class_methods(Held)),
        ?assertEqual({ok, [beta, gamma]}, class_methods(resolve('BT0162RegE')))
    end).

%% BT-6491: a held read of a removed class answers `class_not_found`, through `held_all/3`
%% as through `held/5`: define, resolve, remove, then `class_methods` of the held object.
held_all_removed_class_test_() ->
    {setup, fun() -> setup(settled) end, fun teardown/1, fun() ->
        around_case(fun() ->
            Name = 'BT0162RegC',
            ok = define(Name, [alpha, beta]),
            Held = resolve(Name),
            ?assertNotEqual(undefined, Held),
            ok = remove(Name),
            ?assertEqual(class_not_found, class_methods(Held))
        end)
    end}.

%% The window of the restart limit ends: a class that is down comes back once its
%% restarts fall out of the window (BT-6442). The window is shrunk through the application
%% variable the limit reads, as the executor's restart gap is, with no hook in the runtime.
down_ends_when_the_window_passes_test_() ->
    {setup, fun() -> setup(settled) end, fun teardown/1,
        {timeout, 30, fun() ->
            around_case(fun() ->
                beamtalk_test_boot:with_app_env(
                    beamtalk_runtime,
                    class_restart_limit,
                    #{max => 2, window_ms => 3000},
                    fun down_ends_when_the_window_passes/0
                )
            end)
        end}}.

down_ends_when_the_window_passes() ->
    Name = 'BT0162RegA',
    ok = define(Name, [alpha]),
    ok = exhaust(Name),
    %% Down: the third answer, not "no such class". It has no process (`lookup/1`), and a
    %% read that reaches it is refused (BT-6490).
    ?assertEqual(down, recover(Name)),
    ?assertEqual(undefined, lookup(Name)),
    ?assertEqual(down, responds(Name, alpha)),
    ?assertEqual(down, redefine(Name, [alpha])),
    %% The restarts leave the window: the next caller restarts the class.
    beamtalk_test_wait:until(fun() -> recover(Name) =:= ok end),
    ?assertEqual({ok, true}, method_at(Name, alpha)).

%% A removal racing a held read (BT-6466): the read answers the class's data or
%% `class_not_found`, never a raw `{normal, ...}` / `noproc` exit. Many readers hold the
%% object while the class is removed; each one must land on one of the two answers.
held_read_racing_removal_test_() ->
    {setup, fun() -> setup(settled) end, fun teardown/1, fun() ->
        around_case(fun held_read_racing_removal/0)
    end}.

held_read_racing_removal() ->
    Name = 'BT0162RegC',
    ok = define(Name, [alpha]),
    Held = resolve(Name),
    ?assertNotEqual(undefined, Held),
    Parent = self(),
    Reads = [
        fun() -> class_local_methods(Held) end,
        fun() -> class_methods(Held) end,
        fun() -> class_includes(Held, alpha) end
    ],
    Expected = [{ok, [alpha]}, {ok, [alpha]}, {ok, true}],
    %% Each reader reads until it has seen the class gone, and starts only when told, so
    %% its reads overlap the removal.
    Readers = [
        spawn_link(fun() ->
            receive
                go -> ok
            end,
            Parent ! {answers, self(), read_until_gone(Read, 0)}
        end)
     || Read <- Reads
    ],
    [R ! go || R <- Readers],
    ok = remove(Name),
    lists:foreach(
        fun({Pid, Data}) ->
            receive
                {answers, Pid, Answers} ->
                    [
                        ?assertMatch(X when X =:= Data orelse X =:= class_not_found, A)
                     || A <- Answers
                    ],
                    ?assertEqual(class_not_found, lists:last(Answers))
            after 4000 -> ?assert(false)
            end
        end,
        lists:zip(Readers, Expected)
    ).

read_until_gone(_Read, 100000) ->
    error(never_observed_class_not_found);
read_until_gone(Read, N) ->
    case Read() of
        class_not_found -> [class_not_found];
        Answer -> [Answer | read_until_gone(Read, N + 1)]
    end.

%% A removal that lands while a class is sent to (BT-6472): each send answers the
%% class's method or the structured `class_not_found`, never a raw `{normal, ...}` exit, and
%% the sends end on `class_not_found` once the class is gone.
send_racing_removal_test_() ->
    {setup, fun() -> setup(settled) end, fun teardown/1, fun() ->
        around_case(fun send_racing_removal/0)
    end}.

send_racing_removal() ->
    Name = 'BT0162RegB',
    ok = define(Name, [beta, gamma]),
    Expected = send(Name, beta, dynamic),
    Parent = self(),
    Senders = [
        spawn_link(fun() ->
            receive
                go -> ok
            end,
            Parent ! {answers, self(), read_until_gone(fun() -> send(Name, beta, dynamic) end, 0)}
        end)
     || _ <- [1, 2, 3]
    ],
    [S ! go || S <- Senders],
    ok = remove(Name),
    lists:foreach(
        fun(Pid) ->
            receive
                {answers, Pid, Answers} ->
                    [
                        ?assertMatch(X when X =:= Expected orelse X =:= class_not_found, A)
                     || A <- Answers
                    ],
                    ?assertEqual(class_not_found, lists:last(Answers))
            after 4000 -> ?assert(false)
            end
        end,
        Senders
    ).

%% BT-6499 (the shrunk counterexample of seed `7,8,9`, case 1860): a send to a class that
%% was killed, while a removal of it is in flight, answered `class_not_found` at the removal's
%% mark, though the row was still there and a read after the answer found the class. The
%% send now waits for the removal to return (`ensure_available/1` is the model's own path),
%% so the class is not gone before the removal is done, and is gone after.
send_waits_for_a_removal_in_flight_test_() ->
    {setup, fun() -> setup(settled) end, fun teardown/1, fun() ->
        around_case(fun send_waits_for_a_removal_in_flight/0)
    end}.

send_waits_for_a_removal_in_flight() ->
    Name = 'BT0162RegB',
    ok = define(Name, [beta, gamma]),
    Held = resolve(Name),
    ok = beamtalk_class_removal:mark(Name),
    try
        ok = beamtalk_class_monitor:unwatch(Name),
        ok = beamtalk_test_proc:kill_and_wait(beamtalk_class_registry:whereis_class(Name)),
        Sender = send_async(Name, alpha),
        ok = beamtalk_test_wait:until(fun() -> waiting_for_removal(Sender) end),
        %% The removal is not done: the class is still read, and the send has not answered.
        ?assertEqual({ok, [beta, gamma]}, class_local_methods(Held)),
        finish_removal(Name),
        beamtalk_class_removal:unmark(Name),
        ?assertEqual(class_not_found, await_send(Sender)),
        ?assertEqual(class_not_found, class_local_methods(Held))
    after
        beamtalk_class_removal:unmark(Name)
    end,
    ok = remove(Name).

%% The removal's teardown of a class whose process is dead, run under its mark. Unlike the
%% real removal, which tears down silently (`remove_dead_class_registration/3` with `silent`)
%% and announces only after the module is unloaded, this announces `ClassRemoved` at once
%% (`remove_dead_class_registration/2`); no test here reads the announcement.
finish_removal(Name) ->
    case
        beamtalk_object_class_teardown:remove_dead_class_registration(
            Name, maps:get(Name, ?MODS, undefined)
        )
    of
        {alive, Revived} -> beamtalk_behaviour_intrinsics:stop_class_gen_server(Name, Revived);
        _ -> ok
    end.

%% Is `Sender` parked in `beamtalk_class_removal:await/2`?
waiting_for_removal({Sender, _Ref}) ->
    %% White-box: the wait is a `receive` in `wait_for_mark/4`. A rename wait parks there
    %% too; these tests park only removals, so the match does not tell the two apart.
    case process_info(Sender, current_function) of
        {current_function, {beamtalk_class_removal, wait_for_mark, 4}} -> true;
        _ -> false
    end.

send_async(Name, Sel) ->
    Parent = self(),
    Ref = make_ref(),
    Pid = spawn_link(fun() ->
        Parent ! {Ref, self(), try_send(Name, Sel)}
    end),
    {Pid, Ref}.

try_send(Name, Sel) ->
    try
        send(Name, Sel, dynamic)
    catch
        Class:Reason -> {raw, Class, Reason}
    end.

await_send({Pid, Ref}) ->
    receive
        {Ref, Pid, Answer} -> Answer
    after 4000 -> {error, no_answer}
    end.

%% A define of a class that is down revives it with a fresh restart budget (BT-6471), and a
%% removal clears the history of a class that is down (BT-6470): either way the next kill is
%% restarted, not down.
define_revives_a_down_class_test_() ->
    down_case(fun() ->
        Name = 'BT0162RegA',
        ok = define(Name, [alpha]),
        ok = exhaust(Name),
        ?assertEqual(down, recover(Name)),
        ok = define(Name, [beta]),
        ?assertEqual(ok, recover(Name)),
        ok = kill(Name),
        ?assertEqual(ok, recover(Name))
    end).

%% A define that fails has had no effect (BT-6438): refused by the ABI gate before any
%% process starts, it leaves the class down, with its restart history.
failed_define_leaves_a_down_class_down_test_() ->
    down_case(fun() ->
        Name = 'BT0162RegA',
        ok = define(Name, [alpha]),
        ok = exhaust(Name),
        Bad = (info(Name, [beta]))#{meta => #{class => Name, module_abi => -1}},
        ?assertMatch(
            {error, #beamtalk_error{kind = abi_mismatch}},
            beamtalk_class_registrar:register(Name, Bad)
        ),
        ?assertEqual(down, recover(Name)),
        ?assertNotEqual(ok, beamtalk_class_restart_limit:check(Name))
    end).

remove_clears_the_history_of_a_down_class_test_() ->
    down_case(fun() ->
        Name = 'BT0162RegA',
        ok = define(Name, [alpha]),
        ok = exhaust(Name),
        ok = remove(Name),
        ?assertEqual(ok, beamtalk_class_restart_limit:check(Name)),
        ok = define(Name, [alpha]),
        ok = kill(Name),
        ?assertEqual(ok, recover(Name))
    end).

%% A held read after the removal (the seed `1797,695669,103190034` counterexample).
held_all_after_remove_test_() ->
    down_case(fun() ->
        ok = define('BT0162RegB', [alpha, beta, gamma]),
        Held = resolve('BT0162RegB'),
        ok = remove('BT0162RegB'),
        ?assertEqual(class_not_found, class_methods(Held))
    end).

%% BT-6490: a class that is down exists but is unavailable. Every read or send that reaches
%% it raises the restart-limit error `update_class/2` raises (`down` here), and so does one
%% that walks up the chain to it. It never answers `[]`, and never runs its compiled method.
down_class_is_unavailable_to_a_held_read_test_() ->
    down_case(fun() ->
        ok = define('BT0162RegA', [alpha, beta, gamma]),
        Held = resolve('BT0162RegA'),
        ok = exhaust('BT0162RegA'),
        ?assertEqual(down, class_methods(Held)),
        ?assertEqual(down, class_local_methods(Held)),
        ?assertEqual(down, class_includes(Held, alpha))
    end).

down_class_is_unavailable_to_a_by_name_read_test_() ->
    down_case(fun() ->
        ok = define('BT0162RegA', [alpha]),
        ok = exhaust('BT0162RegA'),
        ?assertEqual(down, responds('BT0162RegA', alpha)),
        ?assertEqual(down, method_at('BT0162RegA', alpha)),
        ?assertEqual(down, send('BT0162RegA', alpha, dynamic)),
        ?assertEqual(down, send('BT0162RegA', alpha, static))
    end).

%% The replay of BT-6490: C's superclass is the down A.
down_superclass_is_unavailable_up_the_chain_test_() ->
    down_case(fun() ->
        ok = define('BT0162RegA', [alpha, beta, gamma]),
        Held = resolve('BT0162RegA'),
        ok = exhaust('BT0162RegA'),
        ?assertEqual(down, class_methods(Held)),
        ok = define('BT0162RegC', [beta, gamma]),
        ?assertEqual(down, send('BT0162RegC', alpha, static)),
        ?assertEqual(down, send('BT0162RegC', alpha, dynamic)),
        %% C holds `beta`: the walk stops there, before it reaches A.
        ?assertEqual({ran, fun_, 'BT0162RegC', [beta, gamma]}, send('BT0162RegC', beta, dynamic)),
        ?assertEqual(true, responds('BT0162RegC', beta)),
        ?assertEqual(down, responds('BT0162RegC', alpha)),
        ?assertEqual(down, class_methods(resolve('BT0162RegC'))),
        %% A define revives it: it answers again.
        ok = define('BT0162RegA', [alpha]),
        ?assertEqual({ran, compiled, 'BT0162RegA', alpha}, send('BT0162RegC', alpha, static))
    end).

%% BT-6490 review: a constructor can run in the receiving class's constructor owner, which
%% answers what it is given. The walk's restart-limit error is a reply, never a raise, and
%% the subclass keeps its process.
down_superclass_does_not_crash_the_subclass_process_test_() ->
    down_case(fun() ->
        ok = define('BT0162RegA', [alpha]),
        ok = define('BT0162RegC', [beta]),
        Pid = beamtalk_class_registry:whereis_class('BT0162RegC'),
        ok = exhaust('BT0162RegA'),
        {error, Error} = beamtalk_class_dispatch:run_class_method(alpha, [], 'BT0162RegC'),
        ?assert(beamtalk_class_restart_limit:is_limit_error(Error)),
        ?assertEqual(Pid, beamtalk_class_registry:whereis_class('BT0162RegC'))
    end).

%% BT-6481: a class killed and redefined around a killed define still spends its whole
%% restart budget and ends down. The shrunk sequence the BT-6437 soak found: `exhaust` timed
%% out because a restart killed while it was published left the class neither restarted nor down.
exhaust_after_kill_remove_and_killed_defines_test_() ->
    recovery_window_case(fun() ->
        ok = kill('BT0162RegB'),
        ok = remove('BT0162RegB'),
        ?assertEqual(ok, define_killed('BT0162RegA', [alpha])),
        ok = define('BT0162RegB', [alpha, beta, gamma]),
        ?assertEqual(ok, define_killed('BT0162RegC', [alpha])),
        ?assertEqual(ok, exhaust('BT0162RegB')),
        ?assertEqual(down, recover('BT0162RegB'))
    end).

%% BT-6488 (ADR 0162 decision 6: a model bug, not a runtime one). In the nightly form
%% `kill/1` returns at the `'DOWN'`, before the monitor has seen it, so the killed class's
%% row and runtime funs are still there. A send to B of a selector only its ancestor C held
%% may still run the killed C's fun, as a row reader may still read C's killed incarnation;
%% once the monitor has handled the death (C is module-less, so it is removed, BT-4646),
%% neither the static-call map nor a shadow flag serves it: both paths answer
%% `does_not_understand`. The model must accept the window answer for an ancestor too: the
%% shrunk counterexample of seed `7,8,9` (case 1482, and the parallel property's prefix),
%% judged by the model in both forms.
send_to_subclass_after_kill_of_ancestor_test_() ->
    recovery_window_case(fun() ->
        ok = define('BT0162RegB', [alpha, beta, gamma]),
        ok = define('BT0162RegC', [alpha, beta, gamma]),
        ok = kill('BT0162RegC'),
        Window = send('BT0162RegB', alpha, static),
        ?assert(
            lists:member(Window, [
                {ran, fun_, 'BT0162RegC', [alpha, beta, gamma]}, does_not_understand
            ])
        ),
        beamtalk_test_wait:sync(beamtalk_class_monitor),
        ?assertEqual(undefined, beamtalk_class_registry:whereis_class('BT0162RegC')),
        ?assertEqual(does_not_understand, send('BT0162RegB', alpha, static)),
        ?assertEqual(does_not_understand, send('BT0162RegB', alpha, dynamic)),
        %% A backed ancestor's static-call map after its restart serves the new
        %% incarnation, never the killed one's patch (ADR 0084). The walk from B stops
        %% at a class that is not there, so C is defined again, without `alpha`.
        ok = define('BT0162RegA', [alpha]),
        ok = define('BT0162RegC', [beta]),
        ok = patch('BT0162RegA', alpha),
        ?assertEqual({ran, patched, 'BT0162RegA', alpha}, send('BT0162RegB', alpha, static)),
        ok = kill('BT0162RegA'),
        beamtalk_test_wait:until(fun() ->
            is_pid(beamtalk_class_registry:whereis_class('BT0162RegA'))
        end),
        beamtalk_test_wait:sync(beamtalk_class_monitor),
        ?assertEqual({ran, compiled, 'BT0162RegA', alpha}, send('BT0162RegB', alpha, static)),
        ?assertEqual({ran, compiled, 'BT0162RegA', alpha}, send('BT0162RegB', alpha, dynamic))
    end).

send_after_kill_of_ancestor_cases_test_() ->
    Cases = [
        [
            {set, {var, 1}, {call, ?MODULE, define, ['BT0162RegB', [alpha, beta, gamma]]}},
            {set, {var, 2}, {call, ?MODULE, define, ['BT0162RegC', [alpha, beta, gamma]]}},
            {set, {var, 3}, {call, ?MODULE, kill, ['BT0162RegC']}},
            {set, {var, 4}, {call, ?MODULE, send, ['BT0162RegB', alpha, Via]}}
        ]
     || Via <- [static, dynamic]
    ],
    [
        {setup, fun() -> setup(Form) end, fun teardown/1, fun() ->
            lists:foreach(
                fun(Cmds) ->
                    reset(),
                    {_, _, Result} = around_case(fun() ->
                        proper_statem:run_commands(?MODULE, Cmds)
                    end),
                    ?assertEqual(ok, Result),
                    ?assertMatch(
                        {ok, _}, beamtalk_test_model:run_parallel(?MODULE, {Cmds, [[], []]})
                    )
                end,
                Cases
            )
        end}
     || Form <- [settled, recovery_window]
    ].

%% BT-6506: a kill of the module-less C overlapping a lookup of C, a define of C, a send and a
%% recover. On 4d7905c (seed `7,8,9`, case 2844) `lookup(C)` stalled about 500 ms and then
%% answered `undefined`. The removal-marks table then died with the first parallel branch that
%% marked a class, so an in-flight restart stopped the class it had started, and the harness
%% locks slept up to 8 s after a release (both BT-6508). Once both were fixed the shape
%% replayed 0 times in 800 (both sends, both selectors). Kept as a case that the parallel
%% property must pass, in both forms.
module_less_kill_overlapping_lookup_and_define_test_() ->
    Cases = [
        {
            [
                {set, {var, 1}, {call, ?MODULE, define, ['BT0162RegC', [alpha, beta, gamma]]}},
                {set, {var, 2}, {call, ?MODULE, define, ['BT0162RegD', [gamma]]}}
            ],
            [
                [
                    {set, {var, 3}, {call, ?MODULE, kill, ['BT0162RegC']}},
                    {set, {var, 4}, {call, ?MODULE, lookup, ['BT0162RegC']}},
                    {set, {var, 5}, {call, ?MODULE, recover, ['BT0162RegD']}}
                ],
                [
                    {set, {var, 6}, {call, ?MODULE, send, ['BT0162RegA', Sel, Via]}},
                    {set, {var, 7}, {call, ?MODULE, lookup, ['BT0162RegC']}},
                    {set, {var, 8}, {call, ?MODULE, responds, ['BT0162RegB', Sel]}},
                    {set, {var, 9}, {call, ?MODULE, define, ['BT0162RegC', [beta]]}}
                ]
            ]
        }
     || Sel <- [alpha, gamma], Via <- [static, dynamic]
    ],
    [
        {setup, fun() -> setup(Form) end, fun teardown/1, fun() ->
            lists:foreach(
                fun(Case) ->
                    ?assertMatch({ok, _}, beamtalk_test_model:run_parallel(?MODULE, Case))
                end,
                Cases
            )
        end}
     || Form <- [settled, recovery_window]
    ].

%% BT-6481: a killed define of a class that two kills have restarted only updates it. The
%% shrunk sequence of seed `1797,689626,130531264` (the BT-6441 soak), which failed on main
%% before the monitor kept one restart budget.
killed_define_after_two_kills_test_() ->
    recovery_window_case(fun() ->
        ok = define('BT0162RegB', [alpha, beta, gamma]),
        ok = kill('BT0162RegB'),
        ok = kill('BT0162RegB'),
        ?assertEqual(ok, define_killed('BT0162RegB', [alpha, beta, gamma])),
        ?assertEqual(ok, recover('BT0162RegB'))
    end).

%% BT-6512: a define takes effect when its row is there. A class object held under the name of
%% a renamed class reads the renamed class until then, and the new one from then on. The
%% define is held just before the row and just after it.
held_read_during_a_define_after_a_rename_test_() ->
    [
        down_case(fun() ->
            ok = define('BT0162RegE', [alpha, beta]),
            Held = resolve('BT0162RegE'),
            ?assertNotEqual(undefined, Held),
            ok = rename('BT0162RegE', 'BT0162RegD'),
            Parent = self(),
            ok = park(Point, 'BT0162RegE'),
            Definer = spawn_link(fun() ->
                Parent ! {defined, self(), define('BT0162RegE', [alpha])}
            end),
            Parked = await_parked('BT0162RegE'),
            %% Released either way, so a failed read leaves the registrar free for the teardown.
            During =
                try
                    [class_includes(Held, alpha), class_includes(Held, beta)]
                after
                    Parked ! {release, 'BT0162RegE'}
                end,
            ?assertEqual([{ok, true}, {ok, HasBeta}], During),
            ?assertEqual(ok, await_answer(defined, Definer)),
            ?assertEqual({ok, true}, class_includes(Held, alpha)),
            ?assertEqual({ok, false}, class_includes(Held, beta))
        end)
     || {Point, HasBeta} <- [{publish_class, true}, {register_xref, false}]
    ].

%% BT-6512, BT-6520: a define of a name whose class a rename is moving, made after the rename
%% has released the old name and before it has published the new name's row. The define waits
%% for the rename, so the renamed class is there under its new name when the define answers.
%% A class object held under the old name then reads the new class. Shrunk from the parallel
%% soak, seed `101,102,103`, case 1800.
define_of_the_old_name_inside_a_rename_test_() ->
    down_case(fun() ->
        ok = define('BT0162RegE', [alpha, beta]),
        Held = resolve('BT0162RegE'),
        Parent = self(),
        ok = park(publish_class, 'BT0162RegD'),
        Renamer = spawn_link(fun() ->
            Parent ! {renamed, self(), rename('BT0162RegE', 'BT0162RegD')}
        end),
        Rename = await_parked('BT0162RegD'),
        Definer = spawn_link(fun() ->
            Parent ! {defined, self(), define('BT0162RegE', [alpha])}
        end),
        try
            ok = beamtalk_test_wait:until(fun() ->
                beamtalk_test_class_row:awaits_registrar(Definer)
            end)
        after
            Rename ! {release, 'BT0162RegD'}
        end,
        ?assertEqual(ok, await_answer(renamed, Renamer)),
        ?assertEqual(ok, await_answer(defined, Definer)),
        ?assert(is_pid(lookup('BT0162RegD'))),
        ?assert(is_pid(lookup('BT0162RegE'))),
        ?assertEqual({ok, false}, class_includes(Held, beta)),
        ?assertEqual([true, false], [responds('BT0162RegE', S) || S <- [alpha, beta]]),
        ?assertEqual([true, true], [responds('BT0162RegD', S) || S <- [alpha, beta]])
    end).

await_parked(Name) ->
    receive
        {parked, Name, Pid} -> Pid
    after 4000 -> error({not_parked, Name})
    end.

await_answer(Tag, From) ->
    receive
        {Tag, From, Answer} -> Answer
    after 4000 -> error({no_answer, Tag})
    end.

%% A rename and a rename back leave no rename record that leads from a name to itself
%% (BT-6512 review): the second rename's own registration drops the record of the first, so
%% the rename does not move it onto itself. A held object follows the class back.
rename_back_records_no_self_loop_test_() ->
    down_case(fun() ->
        ok = define('BT0162RegE', [alpha]),
        Held = resolve('BT0162RegE'),
        ok = rename('BT0162RegE', 'BT0162RegD'),
        ok = rename('BT0162RegD', 'BT0162RegE'),
        %% White-box: no `{X, X, _}` row in the runtime-owned rename table.
        ?assertEqual([], ets:select(beamtalk_class_renames, [{{'$1', '$1', '_'}, [], ['$_']}])),
        ?assertEqual({ok, true}, class_includes(Held, alpha))
    end).

%% BT-6513: every read through a held class object agrees while a removal is in flight. The
%% remover holds its mark (before it stops the class or deletes the row). The class is not gone
%% until the removal returns (BT-6499), so every reader answers from the row; after the removal,
%% every reader answers `class_not_found`. `classMethods` used to raise at the mark while
%% `includesSelector:` read the row, so the second answered `{ok, true}` after the first had
%% said the class was gone. Shrunk from the parallel soak, seed `7,8,9`, case 1878.
held_reads_agree_during_a_removal_test_() ->
    down_case(fun() ->
        ok = define('BT0162RegC', [alpha, beta, gamma]),
        Held = resolve('BT0162RegC'),
        ?assertNotEqual(undefined, Held),
        Parent = self(),
        Remover = spawn_link(fun() ->
            ok = beamtalk_class_removal:mark('BT0162RegC'),
            Parent ! {marked, self()},
            %% sleep: bounded, under EUnit's 5 s case timeout, so a failed case still ends.
            receive
                go -> ok
            after 4000 -> ok
            end,
            Parent ! {removed, self(), remove('BT0162RegC')}
        end),
        receive
            {marked, Remover} -> ok
        after 4000 -> error(not_marked)
        end,
        During =
            try
                [
                    class_methods(Held),
                    class_includes(Held, beta),
                    class_local_methods(Held)
                ]
            after
                Remover ! go
            end,
        ?assertEqual([{ok, [alpha, beta, gamma]}, {ok, true}, {ok, [alpha, beta, gamma]}], During),
        ?assertEqual(ok, await_answer(removed, Remover)),
        ?assertEqual(
            [class_not_found, class_not_found, class_not_found],
            [class_methods(Held), class_includes(Held, beta), class_local_methods(Held)]
        )
    end).

%% BT-6503: a held read resolves the object's name, then reads the row by that name. A rename
%% that moves the class off the resolved name between the two leaves a read of a name no
%% class holds, which answered `class_not_found`: the answer of neither before the rename nor
%% after it. Each case parks the renames at that point: the reader's removal-generation read,
%% which comes after the resolve and before the row read. One rename (shrunk from the parallel
%% soak, seed `101,102,103`, case 1562), and a rename back (the issue's sequence, seed
%% `1797,691339,5754373`): the held object stands for `E` after the first rename, and the
%% rename back moves the class off `E`.
held_read_when_a_rename_moves_the_class_off_the_resolved_name_test_() ->
    [
        {Title,
            down_case([beamtalk_class_removal], fun() ->
                ok = define('BT0162RegE', [alpha, beta]),
                Held = resolve('BT0162RegE'),
                ?assertNotEqual(undefined, Held),
                ok = lists:foreach(fun({Old, New}) -> ok = rename(Old, New) end, Before),
                ?assertEqual(
                    [{ok, true}, {ok, false}],
                    with_rename_after_resolve(Resolved, Moved, fun() ->
                        [class_includes(Held, alpha), class_includes(Held, gamma)]
                    end)
                ),
                ?assertEqual({ok, [alpha, beta]}, class_methods(Held))
            end)}
     || {Title, Before, Resolved, Moved} <- [
            {"one rename", [], 'BT0162RegE', 'BT0162RegD'},
            {"a rename back", [{'BT0162RegE', 'BT0162RegD'}], 'BT0162RegD', 'BT0162RegE'}
        ]
    ].

%% Run `Read` in this process with a rename of `Resolved` to `Moved` made inside its first read
%% of `Resolved`'s removal generation: after the read resolved the name, before it read the row.
%% The rename is the runtime's own (`beamtalk_object_class:rename/2`), made once.
with_rename_after_resolve(Resolved, Moved, Read) ->
    with_rename_inside(beamtalk_class_removal, generation, Resolved, Moved, Read).

%% Run `Read` in this process with a rename of `Resolved` to `Moved` made inside its first call
%% of `Mod:Fun(Resolved)` (an arity-1 function the read calls by name), made once. The case
%% mocks `Mod` (`down_case/2`).
with_rename_inside(Mod, Fun, Resolved, Moved, Read) ->
    with_rename_inside(before_call, Mod, Fun, Resolved, Moved, Read).

%% `with_rename_inside/5`, with the rename made `before_call` (the call answers after the
%% rename) or `after_call` (the call answers before the rename, and the rename finishes before
%% the read goes on).
with_rename_inside(When, Mod, Fun, Resolved, Moved, Read) ->
    with_rename_inside(When, Mod, Fun, Resolved, Resolved, Moved, Read).

%% `with_rename_inside/6`, with the rename made at the first call for the class `Asked`.
with_rename_inside(When, Mod, Fun, Asked, Resolved, Moved, Read) ->
    Reader = self(),
    Armed = atomics:new(1, []),
    try
        ok = meck:expect(Mod, Fun, fun(Name) ->
            Arm =
                Name =:= Asked andalso self() =:= Reader andalso
                    atomics:compare_exchange(Armed, 1, 0, 1) =:= ok,
            Rename = fun() -> {ok, _} = beamtalk_object_class:rename(Resolved, Moved) end,
            case Arm andalso When =:= before_call of
                true -> Rename();
                false -> ok
            end,
            Answer = meck:passthrough([Name]),
            case Arm andalso When =:= after_call of
                true -> Rename();
                false -> ok
            end,
            Answer
        end),
        Answer = Read(),
        ?assertEqual(1, atomics:get(Armed, 1)),
        Answer
    after
        unmock(Mod, Fun, 1)
    end.

%% Run `Read` in this process with a rename of `Resolved` to `Moved` made right after the
%% first resolve of the held name `Held` (`beamtalk_class_registry:current_name/1`), which
%% answers the name it resolved before the rename: the read has the name and has read nothing
%% by it. Made once. The case mocks `beamtalk_class_registry` (`down_case/2`).
with_rename_after_resolving(Held, Resolved, Moved, Read) ->
    with_rename_inside(
        after_call, beamtalk_class_registry, current_name, Held, Resolved, Moved, Read
    ).

%% BT-6519: every read through a class object follows a rename that moves the class off the
%% name it resolved, as `classIncludesSelector:` does above (BT-6503). The rename is made
%% where every one of these reads has resolved the name and not yet read the row: its call of
%% `beamtalk_class_registry:ensure_available_for_row/1` on that name, which each makes before
%% it reads the row, before the fix and after it. Each read runs twice: once with a rename
%% `E` to `D` inside it, then with the rename back inside it (the held object stands for `D`,
%% and the rename moves the class off `D`). Before the fix, `classFieldNames` answered `[]`,
%% the superclass reads answered no superclass and `compiled_includes_selector/2` answered
%% `false`: the answers for a name no class holds.
held_reads_follow_a_rename_after_the_resolve_test_() ->
    [
        {Title,
            down_case([beamtalk_class_registry], fun() ->
                {Held, Meta} = define_renamed_reads_class(),
                ?assertEqual({ok, Expected}, held_read(fun() -> Read(Held, Meta) end)),
                ?assertEqual(
                    [{ok, Expected}, {ok, Expected}],
                    [
                        with_rename_inside(
                            beamtalk_class_registry,
                            ensure_available_for_row,
                            Resolved,
                            Moved,
                            fun() -> held_read(fun() -> Read(Held, Meta) end) end
                        )
                     || {Resolved, Moved} <- [
                            {'BT0162RegE', 'BT0162RegD'}, {'BT0162RegD', 'BT0162RegE'}
                        ]
                    ]
                )
            end)}
     || {Title, Read, Expected} <- renamed_reads()
    ].

%% The class the rename cases read (BT-6519): `E`, a subclass of `C`, with fields, instance
%% methods and a class method, and the held class and metaclass objects for it.
define_renamed_reads_class() ->
    {ok, _} = beamtalk_class_registrar:register('BT0162RegC', #{
        superclass => none, instance_methods => #{gamma => #{arity => 0}}
    }),
    {ok, _} = beamtalk_class_registrar:register('BT0162RegE', #{
        superclass => 'BT0162RegC',
        fields => [x, y],
        instance_methods => #{alpha => #{arity => 0}, beta => #{arity => 0}},
        class_methods => #{make => #{block => fun(_ClassSelf) -> made end, arity => 1}}
    }),
    Held = resolve('BT0162RegE'),
    ?assertNotEqual(undefined, Held),
    Meta = beamtalk_class_object:new_meta(
        'BT0162RegE'
    ),
    {Held, Meta}.

%% `{Title, Read, Expected}` for each read through a class object the rename cases cover:
%% `Read(Held, Meta)` answers `Expected` before the rename and after it.
renamed_reads() ->
    [
        {"classFieldNames", fun(H, _M) -> beamtalk_behaviour_intrinsics:classFieldNames(H) end, [
            x, y
        ]},
        {"superclass",
            fun(H, _M) -> class_names([beamtalk_behaviour_intrinsics:classSuperclass(H)]) end, [
                'BT0162RegC'
            ]},
        {"allSuperclasses",
            fun(H, _M) ->
                class_names(beamtalk_behaviour_intrinsics:classAllSuperclasses(H))
            end,
            ['BT0162RegC']},
        {"metaclass superclass",
            fun(_H, M) ->
                class_names([beamtalk_behaviour_intrinsics:metaclassSuperclass(M)])
            end,
            ['BT0162RegC']},
        {"metaclass allSuperclasses",
            fun(_H, M) ->
                lists:sublist(
                    class_names(beamtalk_behaviour_intrinsics:classAllSuperclasses(M)), 1
                )
            end,
            ['BT0162RegC']},
        {"compiled_includes_selector",
            fun(H, _M) ->
                beamtalk_behaviour_intrinsics:compiled_includes_selector(H, alpha)
            end,
            true},
        {"classMethods",
            fun(H, _M) -> lists:usort(beamtalk_behaviour_intrinsics:classMethods(H)) end, [
                alpha, beta, gamma
            ]},
        {"allFieldNames", fun(H, _M) -> beamtalk_behaviour_intrinsics:classAllFieldNames(H) end, [
            x, y
        ]},
        {"allFieldKinds", fun(H, _M) -> beamtalk_behaviour_intrinsics:classAllFieldKinds(H) end, #{
            x => eager, y => eager
        }},
        {"metaclass classMethods",
            fun(_H, M) -> beamtalk_behaviour_intrinsics:metaclassClassMethods(M) end, [make]},
        {"classLocalMethods",
            fun(H, _M) -> lists:usort(beamtalk_behaviour_intrinsics:classLocalMethods(H)) end, [
                alpha, beta
            ]}
    ].

%% BT-6519, from review: the window inside a rename after it has unregistered the old name
%% and published the row of the new one, and before it drops the old row. A walk that reads
%% the receiver's own level by pid finds no class under the old name there, and the old row
%% is still in place, so `allFieldNames`, `allFieldKinds` and metaclass `classMethods`
%% answered empty for a live class. The renaming class process is parked in that window (in
%% `record_class_pid/2`, between the publish and the drop of the old row) while every read
%% runs; each answers as before the rename. The rename is then let finish.
held_reads_during_an_in_flight_rename_test_() ->
    down_case([beamtalk_class_registry], fun() ->
        {Held, Meta} = define_renamed_reads_class(),
        Test = self(),
        try
            ok = meck:expect(beamtalk_class_registry, record_class_pid, fun(Pid, Name) ->
                case Name of
                    'BT0162RegD' ->
                        Test ! {parked, self()},
                        receive
                            release -> ok
                        after 5000 -> erlang:error(not_released)
                        end;
                    _ ->
                        ok
                end,
                meck:passthrough([Pid, Name])
            end),
            Renamer = spawn_link(fun() ->
                Test ! {renamed, beamtalk_object_class:rename('BT0162RegE', 'BT0162RegD')}
            end),
            Parked =
                receive
                    {parked, Class} -> Class
                after 5000 -> erlang:error(rename_not_parked)
                end,
            Answers = [
                {Title, held_read(fun() -> Read(Held, Meta) end)}
             || {Title, Read, _} <- renamed_reads()
            ],
            Parked ! release,
            receive
                {renamed, Renamed} -> ?assertMatch({ok, _}, Renamed)
            after 5000 -> erlang:error({rename_not_finished, Renamer})
            end,
            ?assertEqual(
                [{Title, {ok, Expected}} || {Title, _, Expected} <- renamed_reads()], Answers
            )
        after
            unmock(beamtalk_class_registry, record_class_pid, 2)
        end
    end).

%% BT-6533: a hierarchy walk resolves each ancestor by name and follows a rename of it. The
%% ancestor here is the superclass `E` of the read class `C`, renamed to `D` in place. The
%% renaming class is parked inside its rename (in `record_class_pid/2`): it has unregistered
%% `E` and its row is still under `E`. Every walking read of `C` then answers as before the
%% rename, and once the rename has finished it answers the same chain under `D` (`C`'s row
%% still names `E`, so the walk follows the rename record). Before the fix the walk read `E`
%% by its registered name, found no class there (during the rename and after it) and ended
%% at `C`: no inherited fields, selectors or superclasses.
walks_follow_a_rename_of_an_ancestor_test_() ->
    down_case([beamtalk_class_registry], fun() ->
        {Held, Meta} = define_ancestor_walks_classes(),
        Before = ancestor_walks(Held, Meta),
        ?assertEqual(ancestor_walks_answer('BT0162RegE'), Before),
        Test = self(),
        During =
            try
                ok = meck:expect(beamtalk_class_registry, record_class_pid, fun(Pid, Name) ->
                    case Name of
                        'BT0162RegD' ->
                            Test ! {parked, self()},
                            receive
                                release -> ok
                            after 5000 -> erlang:error(not_released)
                            end;
                        _ ->
                            ok
                    end,
                    meck:passthrough([Pid, Name])
                end),
                Renamer = spawn_link(fun() ->
                    Test ! {renamed, beamtalk_object_class:rename('BT0162RegE', 'BT0162RegD')}
                end),
                Parked =
                    receive
                        {parked, Class} -> Class
                    after 5000 -> erlang:error(rename_not_parked)
                    end,
                Answers = ancestor_walks(Held, Meta),
                Parked ! release,
                receive
                    {renamed, Renamed} -> ?assertMatch({ok, _}, Renamed)
                after 5000 -> erlang:error({rename_not_finished, Renamer})
                end,
                Answers
            after
                unmock(beamtalk_class_registry, record_class_pid, 2)
            end,
        ?assertEqual(Before, During),
        ?assertEqual(ancestor_walks_answer('BT0162RegD'), ancestor_walks(Held, Meta)),
        %% A walk from a name its caller gives answers for the class that holds that name, and
        %% no class holds `E` now: only an ancestor named in a row is followed (the registry
        %% model's `responds`, from the soak, seed `7,8,9`, case 760).
        ?assertEqual(
            {false, true},
            {
                beamtalk_behaviour_intrinsics:classCanUnderstandFromName('BT0162RegE', gamma),
                beamtalk_behaviour_intrinsics:classCanUnderstandFromName('BT0162RegD', gamma)
            }
        )
    end).

%% BT-6533, from review: the walk has resolved the ancestor `E` (its process) and a rename of
%% `E` to `D` then runs to the end, dropping `E`'s row, before the walk reads the level. The
%% rename is made inside the walk's `ensure_available_for_row/1` of `E`, after it has answered.
%% A level read by the name the walk resolved finds no row there, and `allMethods` answered
%% `C`'s selectors without `E`'s. Each read answers the full chain, with the ancestor under
%% `D`, the name it holds by then (BT-6714). The class is renamed back to `E` after each read.
walks_follow_a_rename_of_an_ancestor_after_its_resolve_test_() ->
    down_case([beamtalk_class_registry], fun() ->
        {Held, Meta} = define_ancestor_walks_classes(),
        Expected = ancestor_walks_answer('BT0162RegD'),
        Answers = lists:map(
            fun({Title, Read}) ->
                Answer = with_rename_inside(
                    after_call,
                    beamtalk_class_registry,
                    ensure_available_for_row,
                    'BT0162RegE',
                    'BT0162RegD',
                    fun() -> held_read(Read) end
                ),
                {ok, _} = beamtalk_object_class:rename('BT0162RegD', 'BT0162RegE'),
                {Title, Answer}
            end,
            ancestor_reads(Held, Meta)
        ),
        ?assertEqual(Expected, Answers)
    end).

%% The classes the ancestor walk cases read (BT-6533): `E` (field `z`, instance method `gamma`,
%% class method `make`) and its subclass `C` (fields `x`, `y`, method `alpha`), and the held
%% class and metaclass objects of `C`.
define_ancestor_walks_classes() ->
    {ok, _} = beamtalk_class_registrar:register('BT0162RegE', #{
        superclass => none,
        fields => [z],
        instance_methods => #{gamma => #{arity => 0}},
        class_methods => #{make => #{block => fun(_ClassSelf) -> made end, arity => 1}}
    }),
    {ok, _} = beamtalk_class_registrar:register('BT0162RegC', #{
        superclass => 'BT0162RegE',
        fields => [x, y],
        instance_methods => #{alpha => #{arity => 0}}
    }),
    Held = resolve('BT0162RegC'),
    ?assertNotEqual(undefined, Held),
    {Held, beamtalk_class_object:new_meta('BT0162RegC')}.

%% The walking reads of `walks_follow_a_rename_of_an_ancestor_test_/0`, each through the held
%% class object of `C` (or its metaclass object), and `respondsTo:`'s walk by name.
ancestor_walks(Held, Meta) ->
    [{Title, held_read(Read)} || {Title, Read} <- ancestor_reads(Held, Meta)].

%% `{Title, Read}` for each read `ancestor_walks/2` runs.
ancestor_reads(Held, Meta) ->
    [
        {"allFieldNames", fun() -> beamtalk_behaviour_intrinsics:classAllFieldNames(Held) end},
        {"allFieldKinds", fun() -> beamtalk_behaviour_intrinsics:classAllFieldKinds(Held) end},
        {"allMethods", fun() ->
            lists:usort(beamtalk_behaviour_intrinsics:classMethods(Held))
        end},
        {"metaclass allMethods", fun() ->
            lists:usort(beamtalk_behaviour_intrinsics:metaclassClassMethods(Meta))
        end},
        {"allSuperclasses", fun() ->
            class_names(beamtalk_behaviour_intrinsics:classAllSuperclasses(Held))
        end},
        {"metaclass allSuperclasses", fun() ->
            lists:sublist(
                class_names(beamtalk_behaviour_intrinsics:classAllSuperclasses(Meta)), 1
            )
        end},
        {"respondsTo: an inherited selector", fun() ->
            beamtalk_behaviour_intrinsics:classCanUnderstandFromName('BT0162RegC', gamma)
        end}
    ].

%% What `ancestor_walks/2` answers when the superclass of `C` is named `Super`.
ancestor_walks_answer(Super) ->
    [
        {"allFieldNames", {ok, [z, x, y]}},
        {"allFieldKinds", {ok, #{x => eager, y => eager, z => eager}}},
        {"allMethods", {ok, [alpha, gamma]}},
        {"metaclass allMethods", {ok, [make]}},
        {"allSuperclasses", {ok, [Super]}},
        {"metaclass allSuperclasses", {ok, [Super]}},
        {"respondsTo: an inherited selector", {ok, true}}
    ].

%% BT-6534: `classShapeVersion` and `classDocForMethod` make the class available with
%% `ensure_class/1`, which waits for a rename that is in flight, so the case above (a rename
%% made after the name is resolved) is not where they meet one. Here the rename is parked
%% inside the renaming class's `record_class_pid/2` (between the publish of the new name's row
%% and the drop of the old one) before the read starts, and the read starts with the held
%% object standing for the old name. The read waits for the rename, then answers for the new
%% name. The renamer is released once the read is waiting.
held_reads_started_during_an_in_flight_rename_test_() ->
    [
        {Title,
            down_case([beamtalk_class_registry], fun() ->
                Held = define_class_facts(),
                try
                    ?assertEqual({ok, Expected}, held_read(fun() -> Read(Held) end)),
                    ?assertEqual({ok, Expected}, read_during_in_flight_rename(Held, Read))
                after
                    remove_fact_classes()
                end
            end)}
     || {Title, Read, Expected} <- [
            {"classShapeVersion", fun(H) -> beamtalk_behaviour_intrinsics:classShapeVersion(H) end,
                3},
            {"classDocForMethod",
                fun(H) -> beamtalk_behaviour_intrinsics:classDocForMethod(H, alpha) end,
                beamtalk_primitive:string_from_binary(<<"alpha doc">>)}
        ]
    ].

%% The same two reads, with the rename made and finished after `ensure_class/1` has answered for
%% the old name and before the row is read (BT-6714): the read answers for the new name.
held_reads_follow_a_rename_after_the_look_up_test_() ->
    [
        {Title,
            down_case([beamtalk_class_registry], fun() ->
                Held = define_class_facts(),
                try
                    ?assertEqual(
                        {ok, Expected},
                        rename_after(beamtalk_class_registry, ensure_class, fun() ->
                            held_read(fun() -> Read(Held) end)
                        end)
                    )
                after
                    remove_fact_classes()
                end
            end)}
     || {Title, Read, Expected} <- [
            {"classShapeVersion", fun(H) -> beamtalk_behaviour_intrinsics:classShapeVersion(H) end,
                3},
            {"classDocForMethod",
                fun(H) -> beamtalk_behaviour_intrinsics:classDocForMethod(H, alpha) end,
                beamtalk_primitive:string_from_binary(<<"alpha doc">>)}
        ]
    ].

%% BT-6714: the other walks by name. The ancestor `E` is renamed to `D` after the walk has
%% found it (`Mod:Fun('BT0162RegE')` has answered) and before the walk reads its row. The walk
%% goes on under `D`.
name_walks_follow_a_rename_of_an_ancestor_test_() ->
    [
        {Title,
            down_case([Mod], fun() ->
                _ = define_ancestor_walks_classes(),
                ?assertEqual(Expected, rename_after(Mod, Fun, Read))
            end)}
     || {Title, Mod, Fun, Read, Expected} <- [
            {"a send: the method lookup", beamtalk_class_metadata, is_published,
                fun() ->
                    {error, Error} = beamtalk_dispatch:lookup(noSuch, [], #{}, #{}, 'BT0162RegC'),
                    Error#beamtalk_error.kind
                end,
                does_not_understand},
            {"Foo >> sel", beamtalk_class_registry, ensure_available,
                fun() ->
                    #{'__selector__' := Selector} =
                        beamtalk_method_resolver:resolve('BT0162RegC', gamma),
                    Selector
                end,
                gamma},
            {"help: the defining class", beamtalk_class_registry, ensure_class,
                fun() -> beamtalk_hierarchy_docs:find_defining_class('BT0162RegC', gamma) end,
                'BT0162RegD'},
            {"help: the defining class of a class method", beamtalk_class_registry, ensure_class,
                fun() -> beamtalk_hierarchy_docs:find_defining_class_method('BT0162RegC', make) end,
                'BT0162RegD'},
            {"help: the methods", beamtalk_class_registry, ensure_class,
                fun() ->
                    #{alpha := {Own, _}, gamma := {Inherited, _}} =
                        beamtalk_hierarchy_docs:collect_flattened_methods('BT0162RegC'),
                    {Own, Inherited}
                end,
                {'BT0162RegC', 'BT0162RegD'}},
            {"help: the class methods", beamtalk_class_registry, ensure_class,
                fun() -> beamtalk_hierarchy_docs:collect_flattened_class_methods('BT0162RegC') end,
                #{make => 'BT0162RegD'}}
        ]
    ].

%% BT-6714: a method that a ClassBuilder class holds as a fun is found by name. The class is
%% renamed after the look-up of the fun has found it (as the class asked, or as the superclass
%% of the subclass asked) and before it reads the row; the method is still found, for the class
%% itself and for one that inherits it.
runtime_fun_follows_a_rename_after_the_look_up_test_() ->
    [
        {Title,
            down_case([Mod], fun() ->
                Method = fun(_Self) -> called end,
                {ok, _} = beamtalk_class_registrar:register('BT0162RegE', #{
                    superclass => none,
                    instance_methods => #{gamma => #{arity => 0, block => Method}}
                }),
                {ok, _} = beamtalk_class_registrar:register('BT0162RegC', #{
                    superclass => 'BT0162RegE', instance_methods => #{}
                }),
                Read = fun() ->
                    case How of
                        look_up ->
                            {ok, Found} = beamtalk_primitive:runtime_instance_method(Asked, gamma),
                            Found(self);
                        send ->
                            beamtalk_primitive:send(#{'$beamtalk_class' => Asked}, gamma, [])
                    end
                end,
                ?assertEqual(
                    called,
                    with_rename_inside(
                        after_call, Mod, Fun, Asked, 'BT0162RegE', 'BT0162RegD', Read
                    )
                )
            end)}
     || {Title, How, Asked, Mod, Fun} <- [
            {"the look-up", look_up, 'BT0162RegE', beamtalk_class_registry, whereis_class},
            {"a send", send, 'BT0162RegE', beamtalk_class_registry, whereis_class},
            {"the look-up in a subclass", look_up, 'BT0162RegC', beamtalk_class_metadata,
                lookup_superclass},
            {"a send to an instance of a subclass", send, 'BT0162RegC', beamtalk_class_metadata,
                lookup_superclass}
        ]
    ].

%% BT-6714: an ancestor that a removal took after the walk found it ends the walk there, as one
%% that is not registered does. The row of `E` is hidden once `ensure_class/1` has answered for
%% it (a removal itself is refused while `E` has the subclass `C`).
name_walks_end_at_a_removed_ancestor_test_() ->
    [
        {Title,
            down_case([beamtalk_class_registry, beamtalk_class_metadata], fun() ->
                _ = define_ancestor_walks_classes(),
                Gone = atomics:new(1, []),
                ok = meck:expect(beamtalk_class_registry, ensure_class, fun(Name) ->
                    Answer = meck:passthrough([Name]),
                    Name =:= 'BT0162RegE' andalso atomics:put(Gone, 1, 1),
                    Answer
                end),
                ok = meck:expect(beamtalk_class_metadata, is_published, fun(Name) ->
                    not (Name =:= 'BT0162RegE' andalso atomics:get(Gone, 1) =:= 1) andalso
                        meck:passthrough([Name])
                end),
                Answer = Read(),
                unmock(beamtalk_class_metadata, is_published, 1),
                ?assertEqual({1, Expected}, {atomics:get(Gone, 1), Answer})
            end)}
     || {Title, Read, Expected} <- [
            {"help: the defining class",
                fun() -> beamtalk_hierarchy_docs:find_defining_class('BT0162RegC', gamma) end,
                'BT0162RegC'},
            {"help: the methods",
                fun() ->
                    maps:keys(beamtalk_hierarchy_docs:collect_flattened_methods('BT0162RegC'))
                end,
                [alpha]}
        ]
    ].

%% `Read()` with `E` renamed to `D` right after its first `Mod:Fun('BT0162RegE')` has answered.
rename_after(Mod, Fun, Read) ->
    with_rename_inside(after_call, Mod, Fun, 'BT0162RegE', 'BT0162RegD', Read).

%% `Read(Held)` started while `E` is being renamed to `D`: the renamer is parked in
%% `record_class_pid/2`, the reader is started, and the renamer is released when the reader
%% is waiting for the rename (`beamtalk_class_removal:await_mark/3`).
read_during_in_flight_rename(Held, Read) ->
    Test = self(),
    try
        ok = meck:expect(beamtalk_class_registry, record_class_pid, fun(Pid, Name) ->
            case Name of
                'BT0162RegD' ->
                    Test ! {parked, self()},
                    receive
                        release -> ok
                    after 5000 -> erlang:error(not_released)
                    end;
                _ ->
                    ok
            end,
            meck:passthrough([Pid, Name])
        end),
        Renamer = spawn_link(fun() ->
            Test ! {renamed, beamtalk_object_class:rename('BT0162RegE', 'BT0162RegD')}
        end),
        Parked =
            receive
                {parked, Renaming} -> Renaming
            after 5000 -> erlang:error(rename_not_parked)
            end,
        %% A read that raises answers `{raised, _}`, not an exit that takes the case with it.
        Reader = spawn_link(fun() ->
            Test !
                {read,
                    try
                        held_read(fun() -> Read(Held) end)
                    catch
                        Class:Reason -> {raised, Class, Reason}
                    end}
        end),
        ok = beamtalk_test_wait:until(fun() -> waiting_for_rename(Reader) end),
        Parked ! release,
        receive
            {renamed, Renamed} -> ?assertMatch({ok, _}, Renamed)
        after 5000 -> erlang:error({rename_not_finished, Renamer})
        end,
        receive
            {read, Answer} -> Answer
        after 5000 -> erlang:error({read_not_finished, Reader})
        end
    after
        unmock(beamtalk_class_registry, record_class_pid, 2)
    end.

waiting_for_rename(Reader) ->
    case erlang:process_info(Reader, current_stacktrace) of
        {current_stacktrace, Frames} ->
            lists:any(fun({Mod, _, _, _}) -> Mod =:= beamtalk_class_removal end, Frames);
        undefined ->
            false
    end.

%% The class names of class and metaclass objects, in order.
class_names(Objs) -> [element(2, Obj) || Obj <- Objs].

%% BT-6534: the reads BT-6519 routed through `held_by_name/2` that the cases above leave out
%% (`classDoc`, `classSourceFile`, `classFieldKinds`, the protocol reads and the subclass reads)
%% follow a rename that moves the class off the name they resolved, as those above do. Each
%% rename is made where the read has resolved the name and not yet read anything by it: a read
%% that names the class by the old name from there answers for a name no class holds (`nil`,
%% `#{}`, `[]`, `false`). `ensure_class_for_row/1` is where the doc, source file and field kind
%% reads make the name available; the protocol and subclass reads call nothing of the registry
%% by that name, so theirs is right after the held name is resolved
%% (`beamtalk_class_registry:current_name/1`).
%% Each read runs twice, as in `held_reads_follow_a_rename_after_the_resolve_test_/0`.
held_reads_of_class_facts_follow_a_rename_after_the_resolve_test_() ->
    [
        {Title,
            down_case([mocked_by(Where)], fun() ->
                Held = define_class_facts(),
                try
                    ?assertEqual({ok, Expected}, held_read(fun() -> Read(Held) end)),
                    %% The answer inside the rename is the answer of a read that began after
                    %% it (`After`), and that is the class's own answer: a rename moves the
                    %% rows that name the class too, the superclass of `F` and the `uses:`
                    %% list (BT-6544).
                    lists:foreach(
                        fun({Resolved, Moved}) ->
                            %% The conformance cache is flushed before each read: a cached
                            %% answer for the old name would hide a read of it.
                            Fresh = fun() ->
                                _ = beamtalk_protocol_registry:invalidate_conforms_cache(),
                                held_read(fun() -> Read(Held) end)
                            end,
                            Inside = rename_inside(Where, Resolved, Moved, Fresh),
                            After = Fresh(),
                            ?assertEqual(
                                {Resolved, Moved, {ok, Expected}}, {Resolved, Moved, After}
                            ),
                            ?assertEqual({Resolved, Moved, After}, {Resolved, Moved, Inside})
                        end,
                        [{'BT0162RegE', 'BT0162RegD'}, {'BT0162RegD', 'BT0162RegE'}]
                    )
                after
                    remove_fact_classes()
                end
            end)}
     || {Title, Where, Read, Expected} <- class_fact_reads()
    ].

%% The rename is made where `Where` says: inside a call of `{Mod, Fun}` on the resolved name, or
%% `resolve`, right after the held name `'BT0162RegE'` is resolved.
rename_inside({Mod, Fun}, Resolved, Moved, Read) ->
    with_rename_inside(Mod, Fun, Resolved, Moved, Read);
rename_inside(resolve, Resolved, Moved, Read) ->
    with_rename_after_resolving('BT0162RegE', Resolved, Moved, Read).

%% The module `rename_inside/4` sets an expectation on.
mocked_by({Mod, _Fun}) -> Mod;
mocked_by(resolve) -> beamtalk_class_registry.

-define(FACTS_PROTOCOL, 'BT0162RegProto').
-define(FACTS_PROTOCOL_MODULE, bt0162_reg_proto).
-define(FACT_SUBCLASSES, ['BT0162RegF', 'BT0162RegG']).
%% The class's module carries a `beamtalk_source` attribute, so `classSourceFile` has an
%% answer that a read of a name no class holds (`nil`) does not give.
-define(FACTS_SOURCE_MODULE, bt0162_reg_source).
-define(FACTS_SOURCE, <<"/bt0162/reg/e.bt">>).

%% `E` with a doc, a documented method, a source file (the class's module, below), fields of
%% both kinds, a shape version, a `uses:` list, and a subclass `F` with its own subclass `G`.
%% The protocol asks for `alpha`, which `E` has. `F` and `G` are outside `?NAMES`, so the
%% model never draws them: `remove_fact_classes/0` removes them.
define_class_facts() ->
    ok = load_source_module(),
    ok = beamtalk_protocol_registry:init(),
    ok = beamtalk_protocol_registry:register_protocol(#{
        name => ?FACTS_PROTOCOL,
        module => ?FACTS_PROTOCOL_MODULE,
        required_methods => [#{selector => alpha, arity => 0}],
        provided_methods => []
    }),
    {ok, _} = beamtalk_class_registrar:register('BT0162RegE', #{
        superclass => none,
        fields => [x, y],
        instance_methods => #{alpha => #{arity => 0}},
        doc => <<"E doc">>,
        method_docs => #{alpha => <<"alpha doc">>},
        shape_version => 3,
        uses => [?FACTS_PROTOCOL],
        module => ?FACTS_SOURCE_MODULE
    }),
    {ok, _} = beamtalk_class_registrar:register('BT0162RegF', #{
        superclass => 'BT0162RegE', instance_methods => #{}
    }),
    {ok, _} = beamtalk_class_registrar:register('BT0162RegG', #{
        superclass => 'BT0162RegF', instance_methods => #{}
    }),
    Held = resolve('BT0162RegE'),
    ?assertNotEqual(undefined, Held),
    Held.

remove_fact_classes() ->
    lists:foreach(fun reset_class/1, [?FACTS_PROTOCOL | ?FACT_SUBCLASSES]),
    ok = beamtalk_protocol_registry:unregister_protocol(?FACTS_PROTOCOL_MODULE),
    beamtalk_test_module:unload(?FACTS_SOURCE_MODULE).

%% `{Title, Where, Read, Expected}`: `Where` is where the rename is made (`rename_inside/4`).
class_fact_reads() ->
    Name = fun(Objs) -> class_names(Objs) end,
    ForRow = {beamtalk_class_registry, ensure_class_for_row},
    ByName = resolve,
    [
        {"classDoc", ForRow, fun(H) -> beamtalk_behaviour_intrinsics:classDoc(H) end,
            beamtalk_primitive:string_from_binary(<<"E doc">>)},
        {"classSourceFile", ForRow, fun(H) -> beamtalk_behaviour_intrinsics:classSourceFile(H) end,
            source_file_answer()},
        {"classFieldKinds", ForRow, fun(H) -> beamtalk_behaviour_intrinsics:classFieldKinds(H) end,
            #{
                x => eager, y => eager
            }},
        {"classConformsTo", ByName,
            fun(H) -> beamtalk_behaviour_intrinsics:classConformsTo(H, ?FACTS_PROTOCOL) end, true},
        %% Other test modules register protocols on the node too: the case asks about its own.
        {"classProtocols", ByName,
            fun(H) ->
                lists:member(?FACTS_PROTOCOL, beamtalk_behaviour_intrinsics:classProtocols(H))
            end,
            true},
        {"classUsedProtocols", ByName,
            fun(H) -> beamtalk_behaviour_intrinsics:classUsedProtocols(H) end, [?FACTS_PROTOCOL]},
        {"classSubclasses", ByName,
            fun(H) -> Name(beamtalk_behaviour_intrinsics:classSubclasses(H)) end, [
                'BT0162RegF'
            ]},
        {"classAllSubclasses", ByName,
            fun(H) -> lists:sort(Name(beamtalk_behaviour_intrinsics:classAllSubclasses(H))) end, [
                'BT0162RegF', 'BT0162RegG'
            ]}
    ].

source_file_answer() ->
    beamtalk_primitive:string_from_binary(?FACTS_SOURCE).

load_source_module() ->
    Meta = #{
        module_abi => beamtalk_module_abi:abi(),
        superclass => none,
        fields => [x, y],
        field_kinds => #{x => eager, y => eager},
        method_info => #{alpha => #{arity => 0}},
        class_method_info => #{},
        process_bound_class_selectors => [new, spawn]
    },
    Source = [
        io_lib:format("-module(~p).~n-export(['__beamtalk_meta'/0]).~n", [?FACTS_SOURCE_MODULE]),
        io_lib:format("-beamtalk_source(~0p).~n", [[?FACTS_SOURCE]]),
        io_lib:format("'__beamtalk_meta'() -> ~0p.~n", [Meta])
    ],
    ok = beamtalk_test_module:load(?FACTS_SOURCE_MODULE, Source).

%% A removal that raises after its mark has removed nothing (BT-6518): the row was never
%% dropped, so a read that overlapped it answers the class. The removal here is the runtime's
%% own (`classRemoveFromSystemByName/1`), made to raise in `await_restarts/1`, the step after
%% `mark/1`. It runs, start to finish, inside the read: after the read has read the removal
%% generation and before it reads the row. The read used to count the removal's unmark as a
%% finished removal and raise `class_not_found` for a class that was still there.
held_read_survives_a_removal_that_raised_after_its_mark_test_() ->
    down_case([beamtalk_class_removal, beamtalk_object_class_read], fun() ->
        ok = define('BT0162RegC', [alpha, beta, gamma]),
        Held = resolve('BT0162RegC'),
        ?assertNotEqual(undefined, Held),
        try
            ok = meck:expect(beamtalk_class_removal, await_restarts, fun(_) ->
                error(injected_after_mark)
            end),
            ok = meck:expect(beamtalk_object_class_read, lookup_named_selectors, fun(K, N) ->
                case erlang:erase(fail_a_removal) of
                    true -> ok = removal_that_raises(N);
                    undefined -> ok
                end,
                meck:passthrough([K, N])
            end),
            erlang:put(fail_a_removal, true),
            ?assertEqual({ok, [alpha, beta, gamma]}, class_methods(Held)),
            ?assertEqual(undefined, erlang:get(fail_a_removal)),
            ?assertEqual({ok, true}, class_includes(Held, beta))
        after
            unmock(beamtalk_object_class_read, lookup_named_selectors, 2),
            unmock(beamtalk_class_removal, await_restarts, 1)
        end
    end).

%% Run the runtime's removal of `Name` in another process (a removal's own process is never
%% held up by its own mark) and wait for it to raise the injected error.
removal_that_raises(Name) ->
    {Pid, Ref} = spawn_monitor(fun() ->
        exit(
            try beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(Name) of
                Answer -> {answered, Answer}
            catch
                error:injected_after_mark -> raised
            end
        )
    end),
    receive
        {'DOWN', Ref, process, Pid, raised} -> ok;
        {'DOWN', Ref, process, Pid, Other} -> error({removal, Other})
    after 4000 -> error(removal_never_ended)
    end.

%% BT-6517: the class side and the instance side of one held class object agree while a
%% removal is in flight, also when the class side has no selectors. The class has instance
%% methods and no class-side methods, so its class-side row is empty. The remover holds its
%% mark; until the removal drops the row, both sides answer the class, and after it both
%% answer `class_not_found`. The empty class side used to answer `class_not_found` from the
%% mark while the instance side still answered the class.
held_class_side_and_instance_side_agree_during_a_removal_test_() ->
    down_case(fun() ->
        {ok, _} = beamtalk_class_registrar:register('BT0162RegC', #{
            superclass => none, instance_methods => #{alpha => #{arity => 0}}
        }),
        Held = resolve('BT0162RegC'),
        ?assertNotEqual(undefined, Held),
        Meta = beamtalk_class_object:new_meta('BT0162RegC'),
        Reads = fun() ->
            [
                class_local_methods(Meta),
                class_methods(Meta),
                class_includes(Meta, alpha),
                class_local_methods(Held),
                class_includes(Held, alpha)
            ]
        end,
        ?assertEqual([{ok, []}, {ok, []}, {ok, false}, {ok, [alpha]}, {ok, true}], Reads()),
        Parent = self(),
        Remover = spawn_link(fun() ->
            ok = beamtalk_class_removal:mark('BT0162RegC'),
            Parent ! {marked, self()},
            %% sleep: bounded, under EUnit's 5 s case timeout, so a failed case still ends.
            receive
                go -> ok
            after 4000 -> ok
            end,
            Parent ! {removed, self(), remove('BT0162RegC')}
        end),
        receive
            {marked, Remover} -> ok
        after 4000 -> error(not_marked)
        end,
        During =
            try
                Reads()
            after
                Remover ! go
            end,
        ?assertEqual([{ok, []}, {ok, []}, {ok, false}, {ok, [alpha]}, {ok, true}], During),
        ?assertEqual(ok, await_answer(removed, Remover)),
        ?assertEqual(lists:duplicate(5, class_not_found), Reads())
    end).

%% A define ends the rename away from its name for good, also when the new class crashes at
%% once: a class object held under the name does not go back to the renamed class.
held_object_does_not_follow_a_rename_past_a_killed_define_test_() ->
    down_case(fun() ->
        ok = define('BT0162RegE', [alpha, beta]),
        Held = resolve('BT0162RegE'),
        ok = rename('BT0162RegE', 'BT0162RegD'),
        ?assertEqual(ok, define_killed('BT0162RegE', [alpha])),
        ?assertEqual(class_not_found, class_includes(Held, beta))
    end).

%% BT-6628: a restart that passed `check/1` while the class still had a slot, and starts
%% after the class is down, starts nothing. A reader (`method_at` during `exhaust`) is held
%% between its check and its start while another restart spends the last slot and that
%% process is killed. It used to bring the class back, so `redefine` answered `ok`, not
%% `down`. The limit is checked again, and the attempt recorded, where the starts are
%% serialised (`beamtalk_class_sup`).
restart_checked_before_the_class_went_down_starts_nothing_test_() ->
    down_case([beamtalk_class_removal], fun() ->
        Name = 'BT0162RegA',
        ok = define(Name, [alpha]),
        %% Only the callers here restart the class, until the first restart watches it again.
        ok = beamtalk_class_monitor:unwatch(Name),
        ok = beamtalk_class_restart_limit:record(Name),
        ok = beamtalk_class_restart_limit:record(Name),
        ok = beamtalk_test_proc:kill_and_wait(beamtalk_class_registry:whereis_class(Name)),
        try
            ok = meck:expect(beamtalk_class_removal, with_restart_lock, fun(N, Fun) ->
                case erlang:erase(park_restart) of
                    undefined ->
                        ok;
                    Parent ->
                        Parent ! {parked, self()},
                        %% sleep: bounded, under EUnit's 5 s case timeout.
                        receive
                            go -> ok
                        after 4000 -> ok
                        end
                end,
                meck:passthrough([N, Fun])
            end),
            Parent = self(),
            Late = spawn_link(fun() ->
                erlang:put(park_restart, Parent),
                Parent ! {answered, self(), beamtalk_class_registry:recover_class(Name)}
            end),
            receive
                {parked, Late} -> ok
            after 4000 -> error(not_parked)
            end,
            ?assertEqual(ok, recover(Name)),
            ok = beamtalk_test_proc:kill_and_wait(beamtalk_class_registry:whereis_class(Name)),
            beamtalk_test_wait:sync(beamtalk_class_monitor),
            ?assertEqual(down, recover(Name)),
            Late ! go,
            ?assertMatch({error, {restart_limit, Name, _, _}}, await_answer(answered, Late)),
            ?assertEqual(undefined, beamtalk_class_registry:whereis_class(Name)),
            ?assertEqual(down, redefine(Name, [alpha]))
        after
            unmock(beamtalk_class_removal, with_restart_lock, 2)
        end
    end).

recovery_window_case(Fun) ->
    {setup, fun() -> setup(recovery_window) end, fun teardown/1, fun() -> around_case(Fun) end}.

down_case(Fun) -> down_case([], Fun).

%% `down_case/1` with `Mods` mocked, passing through, for the whole case. Installing and
%% removing a mock of `beamtalk_class_registry` recompiles 2,100 lines each time (0.7 s in all),
%% so it is done here, outside the 5 s limit of a case, and never in one (BT-6810). A case
%% sets its expectations and takes them back with `unmock/3`. The mocks are removed also when
%% the case was killed at its limit: one left behind fails every later case that mocks it.
down_case(Mods, Fun) ->
    {setup,
        fun() ->
            Fixture = setup(settled),
            lists:foreach(fun(Mod) -> ok = meck:new(Mod, [passthrough, no_link]) end, Mods),
            Fixture
        end,
        fun(Fixture) ->
            lists:foreach(fun meck:unload/1, Mods),
            teardown(Fixture)
        end,
        fun() -> around_case(Fun) end}.

%% `Mod:Fun/Arity` runs the original again.
unmock(Mod, Fun, Arity) ->
    ok = meck:expect(Mod, Fun, Arity, meck:passthrough()).

%% The fixture's mock of `beamtalk_class_publish` keeps no call history (BT-6507): a soak
%% runs 20,000 cases per property on one fixture, and a history that grows with every
%% define made each case slower than the one before, until the soak outran its limit.
fixture_mock_keeps_no_history_test_() ->
    down_case(fun() ->
        ok = define('BT0162RegC', [alpha]),
        ok = redefine('BT0162RegC', [alpha, beta]),
        ?assertEqual([], meck:history(beamtalk_class_publish))
    end).

%% Only when BT_MODEL_CASES is set (the nightly run and `just test-models-soak`).
soak_test_() ->
    beamtalk_test_model:soak(?MODULE, fun() -> setup(recovery_window) end, fun teardown/1).

%% The parallel property also checks real-time order (BT-6436).
real_time_order() -> true.

%% The sequential property runs on pull requests (ADR 0162, decision 4, stage 1 phase 3).
%% The parallel property never does.
pull_request_enabled() -> true.

%%% ===========================================================================
%%% Fixture
%%% ===========================================================================

setup(Form) ->
    ok = persistent_term:put(?FORM_KEY, Form),
    lists:foreach(
        fun(N) -> persistent_term:put({?MODULE, gate_count, N}, counters:new(2, [])) end, ?NAMES
    ),
    beamtalk_test_boot:registry(),
    ?EFFECTS = ets:new(?EFFECTS, [named_table, public, set]),
    StopOwners = beamtalk_test_boot:constructor_owners(),
    Sup = beamtalk_test_boot:ensure_server(beamtalk_class_sup),
    Mon = beamtalk_test_boot:ensure_server(beamtalk_class_monitor),
    Registrar = supervise_registrar(),
    maps:foreach(
        fun(Name, Mod) ->
            stub_module(Name, Mod)
        end,
        ?MODS
    ),
    %% `no_history` (BT-6507): nothing reads the mock's call history, and the fixture lives
    %% for a whole soak property. With history, every define appends to the mock process's
    %% heap, so a case got slower the more cases had run before it: 1.6 ms a case at the
    %% start and 9.7 ms after 8,000 (116 MB of history), and 20,000 cases per property
    %% outran the soak's 900 s per-module limit.
    ok = meck:new(beamtalk_class_publish, [passthrough, no_history]),
    ok = meck:expect(beamtalk_class_publish, register_xref, fun(N, X) ->
        ok = take_kill(N),
        ok = take_park(register_xref, N),
        meck:passthrough([N, X])
    end),
    ok = meck:expect(beamtalk_class_publish, publish_class, fun(Mode, View, Meta, C, X) ->
        ok = take_park(publish_class, maps:get(name, View)),
        Write = write_of(View),
        ok = take_registrar_kill(Write, before_row),
        ok = meck:passthrough([Mode, View, Meta, C, X]),
        ok = note_effect(Write),
        take_registrar_kill(Write, after_row)
    end),
    ok = meck:expect(beamtalk_class_publish, publish_reflection, fun(View) ->
        ok = meck:passthrough([View]),
        note_effect({doc, maps:get(doc, View)})
    end),
    %% A static send installs a call target only once the runtime is ready (BT-3676); a node
    %% that has not started the runtime is not, so the fixture marks it and puts it back.
    Ready = beamtalk_class_shadow_flags:is_ready(),
    ok = beamtalk_class_shadow_flags:mark_ready(),
    reset(),
    #{
        sup => Sup,
        mon => Mon,
        registrar => Registrar,
        ready => Ready,
        stop_owners => StopOwners
    }.

%% The registrar runs under a supervisor of the fixture's own, which restarts it however often
%% it is killed: `beamtalk_runtime_sup` allows five restarts in ten seconds, and would take the
%% runtime down with it. As in a running system, `beamtalk_runtime_sup` is a registered name
%% while the registrar is missing, so a request made then is refused, and is not run by its
%% caller beside the next registrar.
supervise_registrar() ->
    Was =
        case {whereis(beamtalk_runtime_sup), whereis(beamtalk_class_registrar)} of
            {undefined, undefined} ->
                none;
            {undefined, Bare} ->
                ok = beamtalk_test_proc:stop(Bare),
                bare;
            {_Runtime, _} ->
                ok = supervisor:terminate_child(beamtalk_runtime_sup, beamtalk_class_registrar),
                child
        end,
    {ok, Sup} =
        case Was of
            child -> supervisor:start_link(?MODULE, registrar);
            _ -> supervisor:start_link({local, beamtalk_runtime_sup}, ?MODULE, registrar)
        end,
    ok = persistent_term:put({?MODULE, registrar_supervisor}, Sup),
    {Was, Sup}.

init(registrar) ->
    {ok,
        {#{strategy => one_for_one, intensity => 1000000, period => 1}, [
            #{
                id => beamtalk_class_registrar,
                start => {beamtalk_class_registrar, start_link, []}
            }
        ]}}.

%% The registrar that was there before is there again.
release_registrar({Was, Sup}) ->
    ok = beamtalk_test_proc:stop(Sup),
    case Was of
        none ->
            ok;
        bare ->
            _ = beamtalk_test_boot:ensure_server(beamtalk_class_registrar, [], #{unlink => true}),
            ok;
        child ->
            {ok, _} = supervisor:restart_child(beamtalk_runtime_sup, beamtalk_class_registrar),
            ok
    end.

%% A backed class's module: its meta, and a compiled `class_<sel>/1` per selector.
stub_module(Name, Mod) ->
    Sels = maps:get(Name, ?COMPILED),
    Meta = #{
        module_abi => beamtalk_module_abi:abi(),
        superclass => maps:get(Name, ?EDGES, nil),
        fields => [],
        method_info => maps:from_list([{S, #{arity => 0}} || S <- Sels]),
        class_method_info => maps:from_list([
            {?CONSTRUCTOR, #{arity => 1}} | [{S, #{arity => 0}} || S <- Sels]
        ]),
        process_bound_class_selectors => [new, spawn, ?CONSTRUCTOR]
    },
    Source = [
        io_lib:format("-module(~p).~n-export(['__beamtalk_meta'/0~s]).~n", [
            Mod, [io_lib:format(", 'class_~s'/1", [S]) || S <- Sels]
        ]),
        io_lib:format("-export(['class_~s'/2]).~n'class_~s'(_ClassSelf, _) -> ~p:make().~n", [
            ?CONSTRUCTOR, ?CONSTRUCTOR, ?MODULE
        ]),
        io_lib:format("'__beamtalk_meta'() -> ~0p.~n", [Meta]),
        [
            io_lib:format("'class_~s'(_ClassSelf) -> {ran, compiled, ~p, ~p}.~n", [S, Name, S])
         || S <- Sels
        ]
    ],
    ok = beamtalk_test_module:load(Mod, Source).

%% Teardown order (decision 2): unwatch, deliberate stop, sync on the monitor, unload.
teardown(#{
    sup := Sup, mon := Mon, registrar := Registrar, ready := Ready, stop_owners := StopOwners
}) ->
    reset(),
    case Ready of
        true -> ok;
        false -> _ = persistent_term:erase(beamtalk_class_shadow_ready)
    end,
    ok = meck:unload(beamtalk_class_publish),
    maps:foreach(fun(_, Mod) -> beamtalk_test_module:unload(Mod) end, ?MODS),
    ok = release_registrar(Registrar),
    beamtalk_test_boot:stop_server(Mon),
    beamtalk_test_boot:stop_server(Sup),
    ok = StopOwners(),
    true = ets:delete(?EFFECTS),
    persistent_term:erase(?FORM_KEY),
    ok.

form() -> persistent_term:get(?FORM_KEY, settled).

%% Per case, by name (decision 2): each class is removed the way the runtime removes
%% one (`unwatch`, then a deliberate stop of a live process, or a direct removal of a
%% dead class's row). A deliberate stop runs `terminate/2`, which forgets the class's
%% restart-limit history. Then the monitor is synced, so that no queued `'DOWN'`
%% restarts a class after this, and each class is checked once more.
reset() ->
    %% A case killed at its deadline (BT-6489) may have left a `define_killed` armed.
    lists:foreach(fun disarm_kills/1, ?NAMES),
    true = ets:delete_all_objects(?EFFECTS),
    ok = await_registrar(),
    ok = await_registrar(),
    lists:foreach(fun reset_class/1, ?NAMES),
    beamtalk_test_wait:sync(beamtalk_class_monitor),
    lists:foreach(fun reset_class/1, ?NAMES),
    nothing_left().

%% With every class of the pool gone, so is what they left behind: a constructor owner, a table
%% one of its constructors made, the mark of a rename, or a process that holds a name.
nothing_left() ->
    Left = fun() ->
        #{
            owners => [N || N <- ?NAMES, beamtalk_constructor_owner:owners(N) =/= []],
            tables => [T || T <- ets:all(), ets:info(T, name) =:= ?MADE],
            renames => beamtalk_class_registry:unfinished_renames(),
            processes => [N || N <- ?NAMES, beamtalk_class_registry:whereis_class(N) =/= undefined]
        }
    end,
    None = #{owners => [], tables => [], renames => [], processes => []},
    try
        %% A class that crashed for good tells its owner to stop and does not wait for it.
        beamtalk_test_wait:until(fun() -> Left() =:= None end)
    catch
        error:{wait_timeout, _} ->
            #{tables := Tables} = Found = Left(),
            Known = known_owners(Tables),
            %% The next case is not to fail for the same table.
            lists:foreach(fun beamtalk_ets_heir:drop/1, Tables),
            erlang:error({left_behind, Found, Known})
    end.

%% For the counterexample: who owns each table, and what the owners' registry says.
known_owners(Tables) ->
    #{
        table_owners => [{T, ets:info(T, owner), ets:info(T, heir)} || T <- Tables],
        ets_heir => whereis(beamtalk_ets_heir),
        %% There is none before the first constructor owner.
        registry => [
            Row
         || T <- [ets:whereis(beamtalk_constructor_owners)],
            T =/= undefined,
            Row <- ets:tab2list(T)
        ]
    }.

reset_class(Name) ->
    reset_class(Name, 20).

reset_class(Name, 0) ->
    erlang:error({class_not_reset, Name});
reset_class(Name, Left) ->
    ok = beamtalk_class_monitor:unwatch(Name),
    case beamtalk_class_registry:whereis_class(Name) of
        Pid when is_pid(Pid) ->
            %% A class that dies on its own while it is stopped is a pid that is gone:
            %% look again.
            beamtalk_test_proc:stop(Pid),
            reset_class(Name, Left - 1);
        undefined ->
            case
                beamtalk_object_class_teardown:remove_dead_class_registration(
                    Name, maps:get(Name, ?MODS, undefined)
                )
            of
                {alive, _} ->
                    reset_class(Name, Left - 1);
                _ ->
                    %% The restart history is per name, so one case's kills would count
                    %% against the next case's restarts (`restart_limit`); a case starts
                    %% with a clean history, as a removed class does.
                    beamtalk_class_restart_limit:forget(Name)
            end
    end.

%% Decision 2: `beamtalk_test_log:quietly/1` per case. The helper calls this around the
%% commands of one case, after `reset/0`. Reset again afterwards, so that a case answers for
%% what it leaves behind itself (`nothing_left/0`), and can be shrunk and replayed.
around_case(Fun) ->
    beamtalk_test_log:quietly(fun() ->
        Result = Fun(),
        ok = reset(),
        Result
    end).

%%% ===========================================================================
%%% Model
%%% ===========================================================================

backed(Name) -> maps:is_key(Name, ?MODS).

%% A module-backed class takes its selectors from its module (`update_class/2` and
%% `register/2` read `__beamtalk_meta/0`, not the `instance_methods` of the `ClassInfo`),
%% so a definition does not change them. Phase 0 measured this (ADR 0162 evidence).
sels_of(Name, Sels) ->
    maps:get(Name, ?COMPILED, Sels).

%% The free names are two of five: the chain and its backed classes keep most of the draws.
name() ->
    ?M:frequency([
        {6, ?M:elements(?NAMES -- ?FREE)},
        {4, free_name()}
    ]).
free_name() -> ?M:elements(?FREE).
sel() -> ?M:elements(?SELS).
sels() -> ?M:bind(?M:list(sel()), fun lists:usort/1).
via() -> ?M:elements([dynamic, static]).

initial_state() ->
    #{
        classes => #{},
        kills => #{},
        stale => #{},
        handles => [],
        down => #{},
        hist => #{},
        renames => #{},
        patched => #{},
        docs => #{},
        made => []
    }.

command(S = #{handles := Handles, made := Made}) ->
    There = there(S),
    Readers = [
        {3, ?M:call(?MODULE, lookup, [There])},
        {2, ?M:call(?MODULE, responds, [There, sel()])},
        {2, ?M:call(?MODULE, method_at, [There, sel()])},
        {3, ?M:call(?MODULE, resolve, [There])},
        {2, ?M:call(?MODULE, recover, [There])},
        {3, ?M:call(?MODULE, send, [There, sel(), via()])},
        {2, ?M:call(?MODULE, patch, [There, sel()])},
        {3, ?M:call(?MODULE, row, [There])}
    ],
    MadeReaders =
        case Made of
            [] -> [];
            _ -> [{6, ?M:call(?MODULE, read_made, [?M:elements([T || {T, _} <- Made])])}]
        end,
    HeldReaders =
        case Handles of
            [] ->
                [];
            _ ->
                H = ?M:elements([Handle || {Handle, _} <- Handles]),
                [
                    {3, ?M:call(?MODULE, class_methods, [H])},
                    {3, ?M:call(?MODULE, class_local_methods, [H])},
                    {3, ?M:call(?MODULE, class_includes, [H, sel()])},
                    {4, ?M:call(?MODULE, send_held, [H, sel()])},
                    {2, ?M:call(?MODULE, construct_held, [H])}
                ]
        end,
    %% Only what the precondition allows: drawn from any two names, one rename in a hundred
    %% cases would pass it.
    Renames = [
        Command
     || O <- ?FREE,
        N <- ?FREE,
        precondition(S, {call, ?MODULE, rename, [O, N]}),
        Command <- [
            {3, ?M:call(?MODULE, rename, [O, N])},
            {3, ?M:call(?MODULE, rename_interrupted, [O, N, point()])}
        ]
    ],
    ?M:frequency(
        [
            {4, ?M:call(?MODULE, define, [name(), sels()])},
            {2, ?M:call(?MODULE, define_killed, [name(), sels()])},
            {2, ?M:call(?MODULE, define_interrupted, [name(), sels(), point()])},
            {2, ?M:call(?MODULE, redefine, [There, sels()])},
            {2, ?M:call(?MODULE, remove, [There])},
            {2, ?M:call(?MODULE, kill, [There])},
            {1, ?M:call(?MODULE, exhaust, [There])},
            {1, ?M:call(?MODULE, set_doc, [There])},
            {1, ?M:call(?MODULE, kill_registrar, [])},
            {3, ?M:call(?MODULE, construct, [There])},
            {1, ?M:call(?MODULE, kill_owner, [There])}
        ] ++ Renames ++ Readers ++ HeldReaders ++ MadeReaders
    ).

%% A name to use, more often than not one that has a class.
there(#{classes := C}) ->
    case maps:keys(C) of
        [] -> name();
        Names -> ?M:frequency([{2, ?M:elements(Names)}, {1, name()}])
    end.

%% Where the registrar is killed: right before the write of the row, or right after it.
point() -> ?M:elements([before_row, after_row]).

precondition(#{kills := Kills}, {call, _, F, [N | _]}) when F =:= kill; F =:= define_killed ->
    maps:get(N, Kills, 0) < ?MAX_KILLS;
%% `exhaust` spends the whole restart budget of a backed class that has used none of it, so
%% the model knows the class is down afterwards (BT-6442).
precondition(#{classes := C, kills := Kills, down := Down}, {call, _, exhaust, [N]}) ->
    maps:is_key(N, C) andalso backed(N) andalso maps:get(N, Kills, 0) =:= 0 andalso
        not maps:is_key(N, Down);
%% A rename of a class that has been killed would meet its restart: only a class and a target
%% that have used no budget, and are not the same name.
precondition(S, {call, M, rename_interrupted, [O, N, _Point]}) ->
    precondition(S, {call, M, rename, [O, N]});
precondition(#{made := Made}, {call, _, read_made, [T]}) ->
    lists:keymember(T, 1, Made);
precondition(#{classes := C, kills := Kills}, {call, _, rename, [O, N]}) ->
    O =/= N andalso maps:is_key(O, C) andalso not maps:is_key(N, C) andalso
        maps:get(O, Kills, 0) =:= 0 andalso maps:get(N, Kills, 0) =:= 0;
precondition(#{handles := Handles}, {call, _, F, [H | _]}) when
    F =:= class_methods;
    F =:= class_local_methods;
    F =:= class_includes;
    F =:= send_held;
    F =:= construct_held
->
    lists:keymember(H, 1, Handles);
precondition(_, _) ->
    true.

next_state(S, R, Call) ->
    Step = effect_of(S, Call),
    note_history(S, note_made(S, Step, note_docs(S, Step, next_state_live(S, R, Step)))).

%% What an interrupted write does. The row is one insert, so a definition whose registrar is
%% killed before it has done nothing, and one whose registrar is killed after it is a
%% definition. A rename that has begun is finished by the next registrar.
effect_of(#{down := Down}, {call, M, define_interrupted, [N, Sels, Point]}) ->
    case Point of
        after_row when not is_map_key(N, Down) -> {call, M, define, [N, Sels]};
        _ -> {call, M, no_effect, []}
    end;
effect_of(_S, {call, M, rename_interrupted, [O, N, _Point]}) ->
    {call, M, rename, [O, N]};
effect_of(_S, Call) ->
    Call.

%% The class doc: the one of the last definition, or the last edit. It is in the class's row
%% beside the selectors, so the two are read together (`row/1`).
note_docs(Old, Step, S = #{docs := Docs, classes := C, down := Down}) ->
    New =
        case Step of
            {call, _, define, [N, Sels]} ->
                Docs#{N => {defined, Sels}};
            {call, _, Redefine, [N, Sels]} when
                Redefine =:= redefine orelse Redefine =:= define_killed,
                is_map_key(N, C),
                not is_map_key(N, Down)
            ->
                case is_there(Old, N) of
                    true -> Docs#{N => {defined, Sels}};
                    false -> Docs#{N => none}
                end;
            {call, _, set_doc, [N]} when is_map_key(N, C) ->
                Docs#{N => edited};
            %% A restart reads the module, which has none of a definition's own facts.
            {call, _, Kill, [N]} when
                Kill =:= kill orelse Kill =:= exhaust, not is_map_key(N, Down)
            ->
                Docs#{N => none};
            {call, _, rename, [O, N]} when is_map_key(N, C), is_map_key(O, Docs) ->
                case moves(Old, O, N) of
                    true -> Docs#{N => maps:get(O, Docs)};
                    false -> Docs
                end;
            _ ->
                Docs
        end,
    S#{docs := maps:with(maps:keys(C), New)}.

%% The tables the constructors of each class made: `{Made, Class}`, `gone` once the class was
%% removed, and `going` once it crashed for good, because its owner is then told to stop and
%% not waited for. Neither a kill of the owner nor a crash of the class takes them.
note_made(Old, Step, S = #{made := Made}) ->
    Relabel = fun(From, To) ->
        S#{
            made := [
                {T,
                    case N of
                        From -> To;
                        _ -> N
                    end}
             || {T, N} <- Made
            ]
        }
    end,
    case Step of
        {call, _, remove, [N]} ->
            Relabel(N, gone);
        {call, _, kill, [N]} ->
            case is_there(S, N) of
                true -> S;
                false -> Relabel(N, going)
            end;
        {call, _, rename, [O, N]} ->
            case moves(Old, O, N) of
                true -> Relabel(O, N);
                false -> S
            end;
        _ ->
            S
    end.

is_there(#{classes := C}, N) -> is_map_key(N, C).

%% Whether a rename of `O` to `N` takes effect. Not in a parallel run where the class or the
%% target is not as it was generated.
moves(#{classes := C, down := Down}, O, N) ->
    is_map_key(O, C) andalso not is_map_key(N, C) andalso not is_map_key(O, Down).

%% What each class has held so far in the case (`hist`), absent as `[]`: a read that
%% spans several classes may answer from different instants, so the parallel form checks
%% it against everything a class held (BT-6437), the sequential form against `classes`.
note_history(Old0, S = #{hist := Hist}) ->
    Old = live(Old0),
    New = live(S),
    S#{
        hist := lists:foldl(
            fun(N, H) ->
                Now = maps:get(N, New, []),
                case maps:get(N, Old, []) =:= Now of
                    true -> H;
                    false -> H#{N => lists:usort([Now | maps:get(N, H, [[]])])}
                end
            end,
            Hist,
            ?NAMES
        )
    }.

%% A class that is down (BT-6442) stays down until the case ends, or until it is defined
%% (BT-6471: revived, with a fresh restart budget) or removed (BT-6470: the history is
%% cleared). A `kill` finds no process. `redefine` answers the restart-limit error and
%% changes nothing. `define_killed` skips a down class (`skip_if_down/2`): it changes nothing.
next_state_live(S = #{down := Down, kills := K}, R, Call = {call, _, F, [N | _]}) when
    F =:= define; F =:= define_killed; F =:= remove; F =:= kill; F =:= redefine
->
    case Down of
        #{N := _} when F =:= define; F =:= remove ->
            next_state_up(S#{down := maps:remove(N, Down), kills := maps:remove(N, K)}, R, Call);
        #{N := _} ->
            S;
        _ ->
            next_state_up(S, R, Call)
    end;
next_state_live(S, R, Call) ->
    next_state_up(S, R, Call).

next_state_up(
    S = #{classes := C, stale := St, patched := P, renames := Rn}, _R, {call, _, define, [N, Sels]}
) ->
    %% A class registering the name ends the record that leaves it (`record_class_pid/2`).
    S#{
        classes := C#{N => sels_of(N, Sels)},
        stale := maps:remove(N, St),
        patched := maps:remove(N, P),
        renames := maps:remove(N, Rn)
    };
next_state_up(S = #{classes := C, renames := Rn}, _R, {call, _, rename, [O, N]}) ->
    case moves(S, O, N) of
        true ->
            %% The registrar's order: the new name registers (dropping the record that
            %% leaves it), then the records that lead to the old name move on, and the
            %% old name leads to the new one.
            Moved = maps:map(
                fun
                    (_, T) when T =:= O -> N;
                    (_, T) -> T
                end,
                maps:remove(N, Rn)
            ),
            S#{classes := maps:remove(O, C#{N => maps:get(O, C)}), renames := Moved#{O => N}};
        false ->
            S
    end;
next_state_up(S = #{classes := C}, R, {call, M, define_killed, [N, Sels]}) ->
    case C of
        %% A class that is there is only updated: no new process, so none to kill.
        #{N := _} ->
            next_state_up(S, R, {call, M, redefine, [N, Sels]});
        _ ->
            %% A module-less class is there and gone again within the command. A read of a
            %% subclass that overlaps it may have met the class, so the history has it.
            Defined = note_history(S, next_state_up(S, R, {call, M, define, [N, Sels]})),
            next_state_up(Defined, R, {call, M, kill, [N]})
    end;
next_state_up(S = #{classes := C, stale := St, patched := P}, _R, {call, _, redefine, [N, Sels]}) ->
    case C of
        #{N := _} ->
            S#{
                classes := C#{N => sels_of(N, Sels)},
                stale := maps:remove(N, St),
                patched := maps:remove(N, P)
            };
        _ ->
            S
    end;
%% The patch is not among the methods that the registrar keeps with the row
%% (`beamtalk_test_class_row:install_class_fun/3`), and an edit writes the row with those.
next_state_up(S = #{patched := P}, _R, {call, _, set_doc, [N]}) ->
    S#{patched := maps:remove(N, P)};
next_state_up(S = #{classes := C, patched := P}, _R, {call, _, patch, [N, Sel]}) ->
    case patchable(S, N, Sel) of
        true -> S#{patched := P#{N => lists:usort([Sel | maps:get(N, P, [])])}};
        false -> S#{classes := C}
    end;
next_state_up(
    S = #{classes := C, stale := St, handles := Hs, kills := K, patched := P, renames := Rn},
    _R,
    {call, _, remove, [N]}
) ->
    %% A removal forgets the restart history, whether the class was up or down, and the
    %% records that lead to the name (`forget_renames_to/1`).
    S#{
        renames := maps:filter(fun(_, T) -> T =/= N end, Rn),
        patched := maps:remove(N, P),
        kills := maps:remove(N, K),
        classes := maps:remove(N, C),
        stale := maps:remove(N, St),
        handles := Hs
    };
next_state_up(
    S = #{classes := C, kills := K, stale := St, handles := Hs, patched := P0, renames := Rn},
    _R,
    {call, _, kill, [N]}
) ->
    case C of
        #{N := Before} ->
            %% A class object stands for its name (BT-6432), so a kill changes no
            %% handle: it reads whichever class holds the name now.
            Hs1 = Hs,
            %% The killed incarnation's row stays readable by a held class object
            %% until the restart replaces it (the nightly form).
            S1 = S#{
                handles := Hs1,
                %% The restart reads the module again: a runtime fun is gone.
                patched := maps:remove(N, P0),
                kills := K#{N => maps:get(N, K, 0) + 1},
                stale := St#{N => lists:usort([Before | maps:get(N, St, [])])}
            },
            case backed(N) of
                true ->
                    S1#{classes := C#{N => maps:get(N, ?COMPILED)}};
                %% BT-6559: a module-less class has nothing to restart from, so the kill
                %% removes it, and with it the records that lead to its name: a held
                %% object that followed a rename to it reads `class_not_found`.
                false ->
                    S1#{
                        classes := maps:remove(N, C),
                        renames := maps:filter(fun(_, T) -> T =/= N end, Rn)
                    }
            end;
        _ ->
            S
    end;
next_state_up(
    S = #{kills := K, stale := St, down := Down, classes := C, patched := P},
    _R,
    {call, _, exhaust, [N]}
) ->
    %% The restart budget is spent and the last kill was not restarted: down. The class
    %% keeps its row, so a row reader in the nightly form may still see the killed
    %% incarnation's selectors, as after any kill.
    S#{
        kills := K#{N => ?MAX_KILLS},
        down := Down#{N => true},
        patched := maps:remove(N, P),
        stale := St#{N => lists:usort([maps:get(N, C) | maps:get(N, St, [])])}
    };
next_state_up(S = #{classes := C, handles := Hs}, R, {call, _, resolve, [N]}) ->
    case C of
        #{N := _} -> S#{handles := [{R, N} | Hs]};
        _ -> S
    end;
next_state_up(S = #{made := Made}, R, {call, _, construct, [N]}) ->
    case is_map_key(N, live(S)) of
        true -> S#{made := [{R, N} | Made]};
        false -> S
    end;
next_state_up(S, R, {call, M, construct_held, [H]}) ->
    next_state_up(S, R, {call, M, construct, [sent_name(S, H)]});
next_state_up(S, _R, _Call) ->
    S.

postcondition(_S, {call, _, F, _}, R) when F =:= define; F =:= define_killed ->
    R =:= ok;
postcondition(#{down := Down}, {call, _, redefine, [N, _]}, R) when is_map_key(N, Down) ->
    R =:= down;
postcondition(#{classes := C}, {call, _, redefine, [N, _]}, R) ->
    case C of
        #{N := _} -> R =:= ok;
        _ -> R =:= not_found
    end;
postcondition(S, {call, _, rename, [O, N]}, R) ->
    case moves(S, O, N) of
        true -> R =:= ok;
        false -> R =:= not_renamed
    end;
%% A write that was running when the registrar died answers a structured error, whether or not
%% it took effect.
postcondition(S, {call, _, rename_interrupted, [O, N, _Point]}, R) ->
    case moves(S, O, N) of
        true -> R =:= registrar_down;
        false -> R =:= not_renamed
    end;
postcondition(#{down := Down}, {call, _, define_interrupted, [N, _, _]}, R) ->
    case Down of
        #{N := _} -> R =:= skipped;
        _ -> R =:= registrar_down
    end;
postcondition(_S, {call, _, kill_registrar, []}, R) ->
    R =:= ok;
postcondition(#{classes := C, stale := St}, {call, _, set_doc, [N]}, R) ->
    case C of
        #{N := _} -> R =:= ok;
        %% The row of a class that crashed for good, until it is removed (the nightly form).
        _ when is_map_key(N, St) -> R =:= ok orelse R =:= not_found;
        _ -> R =:= not_found
    end;
postcondition(S, {call, _, row, [N]}, R) ->
    row_is(S, N, R);
%% The class the send went to moved on while it was under way (`moved_on/3`).
postcondition(_S, {call, _, F, _}, moved_on) when
    F =:= send; F =:= construct; F =:= send_held; F =:= construct_held
->
    ?M:concurrent();
postcondition(S, {call, _, construct, [N]}, R) ->
    case view(S) of
        #{N := down} -> R =:= down;
        #{N := _} -> is_made(R) orelse (R =:= owner_killed andalso ?M:concurrent());
        _ -> R =:= class_not_found
    end;
%% A `resolve` that raced a removal in a parallel run holds no class object.
postcondition(_S, {call, _, F, [H | _]}, unresolved) when F =:= send_held; F =:= construct_held ->
    H =:= undefined;
postcondition(S, {call, M, construct_held, [H]}, R) ->
    postcondition(S, {call, M, construct, [sent_name(S, H)]}, R);
postcondition(S, {call, _, send_held, [H, Sel]}, R) ->
    sent(S, sent_name(S, H), Sel, R);
postcondition(_S, {call, _, kill_owner, _}, R) ->
    R =:= ok;
postcondition(#{made := Made}, {call, _, read_made, [T]}, R) ->
    case lists:keyfind(T, 1, Made) of
        _ when R =:= unresolved -> not is_made(T);
        %% The row goes first and the owner's tables next: a removal is not one step for a
        %% reader that overlaps it. `nothing_left/0` finds a table that stays.
        {_, gone} -> R =:= gone orelse (R =:= kept andalso ?M:concurrent());
        {_, going} -> R =:= gone orelse R =:= kept;
        {_, _Class} -> R =:= kept
    end;
postcondition(_S, {call, _, remove, _}, R) ->
    R =:= ok;
postcondition(_S, {call, _, exhaust, _}, R) ->
    R =:= ok;
%% The third answer (BT-6442): a class that is down answers the restart-limit error, not
%% "no such class".
postcondition(#{classes := C, down := Down}, {call, _, recover, [N]}, R) ->
    case {Down, C} of
        {#{N := _}, _} -> R =:= down;
        {_, #{N := _}} -> R =:= ok;
        _ -> R =:= not_registered
    end;
%% Two killers may both find the process alive: a kill has no postcondition.
postcondition(_S, {call, _, kill, _}, _R) ->
    true;
postcondition(S, {call, _, lookup, [N]}, R) ->
    C = live(S),
    is_pid(R) =:= maps:is_key(N, C);
postcondition(S, {call, _, responds, [N, Sel]}, R) ->
    R =:= understands(view(S), N, Sel) orelse spans_instants(S, N, Sel, R);
postcondition(S, {call, _, method_at, [N, Sel]}, R) ->
    C = view(S),
    case C of
        #{N := _} ->
            case understands(C, N, Sel) of
                down ->
                    R =:= down;
                Understood ->
                    R =:= {ok, Understood} orelse
                        (is_tuple(R) andalso element(1, R) =:= ok andalso
                            spans_instants(S, N, Sel, element(2, R)))
            end;
        _ ->
            R =:= not_found
    end;
postcondition(S, {call, _, resolve, [N]}, R) ->
    C = live(S),
    (R =/= undefined) =:= maps:is_key(N, C);
postcondition(S, {call, _, send, [N, Sel, _Via]}, R) ->
    sent(S, N, Sel, R);
postcondition(S, {call, _, patch, [N, Sel]}, R) ->
    R =:=
        case patchable(S, N, Sel) of
            true -> ok;
            false -> skipped
        end;
postcondition(S, {call, _, class_methods, [H]}, R) ->
    held_all(S, H, R);
postcondition(S, {call, _, class_local_methods, [H]}, R) ->
    held(S, H, fun(Sels) -> {ok, Sels} end, R, row);
postcondition(S, {call, _, class_includes, [H, Sel]}, R) ->
    held(S, H, fun(Sels) -> {ok, lists:member(Sel, Sels)} end, R, row).

%% One read of the row: the selectors and the doc of one definition, or of the edit after it
%% (`row/1` answers `torn` for a row whose own facts disagree). In the nightly form the killed
%% incarnation's row may still be there, with the doc it had.
row_is(#{classes := C, docs := Docs, stale := St}, N, R) ->
    Now =
        case C of
            #{N := Sels} -> {row, Sels, maps:get(N, Docs)};
            _ -> not_found
        end,
    R =:= Now orelse
        case {St, R} of
            {#{N := Killed}, {row, Seen, _Doc}} -> lists:member(Seen, Killed);
            _ -> false
        end.

is_made({made, _Table, _Key}) -> true;
is_made(_) -> false.

%% The classes that have a process. A class that is down is in `classes` but has none: the
%% name resolvers (`lookup/1`, `resolve/1`) answer `undefined` for it.
live(#{classes := C, down := Down}) ->
    maps:without(maps:keys(Down), C).

%% A class that is down exists but is unavailable (BT-6490, ADR 0162): it has its row and its
%% name, and no process. Every read or send that reaches it, including a walk up the
%% superclass chain, raises the restart-limit error (`down` here), never `[]`, `false`, or
%% the answer of its compiled method. `view/1` is `classes` with each down class as `down`;
%% the readers walk it (`understands/3`, `chain_sels/2`, `sent_answer/4`, `held/5`).
view(#{classes := C, down := Down}) ->
    maps:fold(fun(N, _, Acc) -> Acc#{N => down} end, C, maps:with(maps:keys(C), Down)).

%% A class object stands for its class name, not for one process (BT-6432): every read
%% through it resolves the name and answers for whichever class holds it now, or raises
%% the structured `class_not_found` when none does (BT-6466), and never
%% exits. A row reader (`row`) is the same in the model; in the nightly form it may also answer from the killed incarnation's row
%% (`stale`) until the restart replaces it. A `resolve` that raced a removal in a parallel
%% run holds no class object (`undefined`): there is nothing to read (`unresolved`).
held(_S, _H, _Answer, unresolved, _Kind) ->
    true;
held(S = #{stale := St, down := Down0}, H, Answer, R, Kind) ->
    C = view(S),
    N = held_name(S, H),
    Now =
        case maps:find(N, C) of
            {ok, down} -> [down];
            {ok, Sels0} -> [Answer(Sels0)];
            error -> [class_not_found]
        end,
    Window =
        case {form(), Kind} of
            {recovery_window, row} when not is_map_key(N, Down0) ->
                [Answer(Sels) || Sels <- maps:get(N, St, [])];
            _ ->
                []
        end,
    lists:member(R, Now ++ Window).

%% The name a send to the class object `H` of an earlier `resolve` goes to: the name it holds.
sent_name(#{handles := Hs}, H) ->
    {H, Held} = lists:keyfind(H, 1, Hs),
    Held.

%% The name of the class that a read through the class object `H` answers for.
held_name(S = #{handles := Hs}, H) ->
    {H, Held} = lists:keyfind(H, 1, Hs),
    current_name(S, Held).

%% The name a class object that holds `Held` stands for (`beamtalk_class_registry:current_name/1`):
%% the held name when a class holds it (a class that is down holds its row), else the rename
%% record, followed hop by hop. A chain that ends at no class leaves a name nothing holds,
%% which reads empty.
current_name(#{classes := C, renames := Rn}, Held) ->
    current_name(C, Rn, Held, Held, length(?NAMES) + 1).

current_name(_C, _Rn, Name, _Held, 0) ->
    Name;
current_name(C, Rn, Name, Held, Left) ->
    case maps:is_key(Name, C) of
        true ->
            Name;
        false ->
            case Rn of
                #{Name := Next} when Next =/= Held -> current_name(C, Rn, Next, Held, Left - 1);
                _ -> Name
            end
    end.

%% The selectors a read of `N` and its ancestors can see, as `Sel`'s answer (BT-6437): the
%% walk goes from `N` up the superclass edges and stops at the first class that is not
%% there (`walk_step/5` ends the walk with what it has).
understands(C, N, Sel) ->
    case C of
        #{N := down} ->
            down;
        #{N := Sels} ->
            case lists:member(Sel, Sels) of
                true ->
                    true;
                false ->
                    case ?EDGES of
                        #{N := Up} -> understands(C, Up, Sel);
                        _ -> false
                    end
            end;
        _ ->
            false
    end.

%% The selectors of `N` and its ancestors, or `down` when the walk reaches a class that is down.
chain_sels(C, N) ->
    case C of
        #{N := down} ->
            down;
        #{N := Sels} ->
            case ?EDGES of
                #{N := Up} ->
                    case chain_sels(C, Up) of
                        down -> down;
                        UpSels -> lists:usort(Sels ++ UpSels)
                    end;
                _ ->
                    Sels
            end;
        _ ->
            []
    end.

%% The contract (ADR 0162): a read that spans several classes is linearizable per step,
%% not a snapshot of the hierarchy. A step may see a class before a concurrent change and
%% the next step an ancestor after another, so the answer can match no single instant.
%% Per step: `true` needs a class on the chain that held `Sel` at some point of the case,
%% and `false` needs every class on the chain to have lacked it at some point. The check
%% applies only while a parallel run is judged (`beamtalk_test_model:concurrent/0`); a
%% sequential case, where no command overlaps another, has to match the state exactly.
spans_instants(S = #{hist := Hist}, N, Sel, R) ->
    C = live(S),
    beamtalk_test_model:concurrent() andalso
        begin
            Chain = chain_names(N),
            Held = fun(K) ->
                [Sels || Sels <- [maps:get(K, C, []) | maps:get(K, Hist, [[]])]]
            end,
            case R of
                true ->
                    lists:any(
                        fun(K) -> lists:any(fun(L) -> lists:member(Sel, L) end, Held(K)) end, Chain
                    );
                false ->
                    lists:all(
                        fun(K) -> lists:any(fun(L) -> not lists:member(Sel, L) end, Held(K)) end,
                        Chain
                    );
                _ ->
                    false
            end
        end.

chain_names(N) ->
    case ?EDGES of
        #{N := Up} -> [N | chain_names(Up)];
        _ -> [N]
    end.

%% `allMethods` through a class object: the union over the chain, read by name at each
%% step. Exact against the state, or (parallel) a subset of everything the chain held.
held_all(_S, _H, unresolved) ->
    true;
held_all(S = #{hist := Hist, classes := All}, H, R) ->
    C = live(S),
    N = held_name(S, H),
    %% No class holds the name: the structured `class_not_found` (BT-6466, BT-6491). A class
    %% that is down still holds it: the read raises the restart-limit error (BT-6490).
    case maps:is_key(N, All) of
        false -> R =:= class_not_found;
        true -> held_all_present(R, S, C, N, Hist)
    end.

held_all_present(R, S, C, N, Hist) ->
    case chain_sels(view(S), N) of
        down -> R =:= down;
        Sels -> R =:= {ok, Sels} orelse held_all_spans(R, C, N, Hist)
    end.

held_all_spans(R, C, N, Hist) ->
    beamtalk_test_model:concurrent() andalso
        case R of
            {ok, Got} ->
                Ever = lists:usort(
                    lists:append([
                        lists:append(maps:get(K, Hist, [[]]) ++ [maps:get(K, C, [])])
                     || K <- chain_names(N)
                    ])
                ),
                (Got -- Ever) =:= [];
            _ ->
                false
        end.

%% A message sent to the class (BT-6441): the dispatch path answers what the class holds
%% now, looked up along the superclass edges (`?EDGES`, BT-6437) from the receiver up, as the
%% class-side walk does, stopping at a class that is not there. The first class on the chain
%% that holds the selector runs it: a backed class's compiled `class_<sel>/1`, an unbacked
%% class's runtime fun (`class_methods` of the `ClassInfo`, which is what a `ClassBuilder`
%% installs), or a `patch/2` fun that shadows the compiled one. No class holds it:
%% `does_not_understand`. No class holds the name: `class_not_found`. It never runs a method
%% the class dropped, or a removed class's: that is what a stale shadow flag or static-call
%% map shows as. In the nightly form the killed incarnation's row, of the receiver or of an ancestor, may still answer
%% (`stale`), as for the row readers. A send that spans classes is linearizable per step,
%% as the other chain reads are (`sent_spans/4`).
sent(S = #{stale := St, patched := P}, N, Sel, R) ->
    C = view(S),
    Now =
        case C of
            #{N := _} -> [sent_answer(C, P, N, Sel)];
            _ -> [class_not_found]
        end,
    %% The window is the whole chain's (BT-6488): an ancestor killed by the command before
    %% may still answer from its killed incarnation, as the receiver may.
    Window =
        case form() of
            recovery_window ->
                [
                    sent_answer(C1, P1, N, Sel)
                 || {C1, P1} <- incarnations(C, P, St, Sel, chain_names(N)), is_map_key(N, C1)
                ];
            settled ->
                []
        end,
    lists:member(R, Now ++ Window) orelse sent_spans(S, N, Sel, R).

%% Every mix of the chain's classes as they are now and as a killed incarnation of each
%% was (with or without a patch of `Sel`, which the restart dropped). A class that is down has
%% no incarnation to answer from.
incarnations(C, P, _St, _Sel, []) ->
    [{C, P}];
incarnations(C, P, St, Sel, [K | Ks]) ->
    [
        Mix
     || {C1, P1} <- incarnations(C, P, St, Sel, Ks),
        Mix <- [
            {C1, P1}
            | [{C1#{K => Sels}, P1#{K => Pn}} || Sels <- maps:get(K, St, []), Pn <- [[], [Sel]]]
        ]
    ].

sent_answer(C, P, K, Sel) ->
    case C of
        #{K := down} ->
            down;
        #{K := Sels} ->
            case lists:member(Sel, Sels) of
                true -> ran(K, Sels, Sel, lists:member(Sel, maps:get(K, P, [])));
                false -> sent_up(C, P, K, Sel)
            end;
        _ ->
            does_not_understand
    end.

sent_up(C, P, K, Sel) ->
    case ?EDGES of
        #{K := Up} -> sent_answer(C, P, Up, Sel);
        _ -> does_not_understand
    end.

ran(K, _Sels, Sel, true) -> {ran, patched, K, Sel};
ran(K, _Sels, Sel, false) when is_map_key(K, ?MODS) -> {ran, compiled, K, Sel};
ran(K, Sels, _Sel, false) -> {ran, fun_, fun_tag(K), Sels}.

%% The name a runtime fun answers with. A free class keeps its fun across a rename, so its answer
%% names the pool, not the name it was defined under (BT-6486).
fun_tag(Name) ->
    case lists:member(Name, ?FREE) of
        true -> free;
        false -> Name
    end.

%% While a parallel run is judged: a step may see a class before a concurrent change and the
%% next step an ancestor after another. A class on the chain ran it if it held the selector
%% (with these selectors, for a fun) at some point of the case; no class holds it if every
%% class on the chain lacked it at some point.
sent_spans(#{hist := Hist} = S, N, Sel, R) ->
    C = live(S),
    beamtalk_test_model:concurrent() andalso
        begin
            Held = fun(K) -> [maps:get(K, C, []) | maps:get(K, Hist, [[]])] end,
            case R of
                does_not_understand ->
                    lists:all(
                        fun(K) -> lists:any(fun(L) -> not lists:member(Sel, L) end, Held(K)) end,
                        chain_names(N)
                    );
                {ran, fun_, Tag, Sels} ->
                    lists:any(
                        fun(K) ->
                            fun_tag(K) =:= Tag andalso lists:member(Sels, Held(K)) andalso
                                lists:member(Sel, Sels)
                        end,
                        chain_names(N)
                    );
                {ran, _, K, Sel} ->
                    lists:member(K, chain_names(N)) andalso
                        lists:any(fun(L) -> lists:member(Sel, L) end, Held(K));
                _ ->
                    false
            end
        end.

%% A compiled class-side method of a backed class that exists can be shadowed by a runtime fun.
patchable(S, N, Sel) ->
    backed(N) andalso lists:member(Sel, maps:get(N, live(S), [])).

%%% ===========================================================================
%%% The calls the commands make
%%% ===========================================================================

%% `ClassInfo` of a pool class. A backed class names its module, as the compiler does.
info(Name, Sels) ->
    Base = #{
        superclass => maps:get(Name, ?EDGES, none),
        instance_methods => maps:from_list([{S, #{arity => 0}} || S <- Sels]),
        %% An unbacked class's class-side methods are runtime funs that answer the
        %% selector set they were defined with, so a replaced one is told apart. A backed
        %% class takes its class-side methods from its module's meta, which wins.
        class_methods => maps:from_list([
            {S, #{block => Block, arity => Arity}}
         || {S, Block, Arity} <- [
                {?CONSTRUCTOR, fun(_ClassSelf, _) -> make() end, 2}
                | [{S, class_fun(Name, Sels), 1} || S <- Sels]
            ],
            not backed(Name)
        ]),
        %% The same definition once more, in other columns of the row (`row/1`). The number
        %% tells one write from another (`write_of/1`).
        fields => Sels,
        doc => doc(lists:join($,, [atom_to_binary(S) || S <- Sels]))
    },
    case maps:find(Name, ?MODS) of
        {ok, Mod} -> Base#{module => Mod};
        error -> Base
    end.

doc(Text) ->
    iolist_to_binary([Text, $#, beamtalk_test_unique:id()]).

class_fun(Name, Sels) ->
    fun(_ClassSelf) -> {ran, fun_, fun_tag(Name), Sels} end.

%%% ---------------------------------------------------------------------------
%%% Excluded sequences (ADR 0162, decision 6)
%%%
%%% A runtime bug or an undecided contract is filed as its own issue, and the sequence
%%% is not generated until it is settled. Two commands on one class name are kept apart
%%% by a named lock; only the pairs listed here are, so every other overlap still runs.
%%% The locks are always taken in the order of `?LOCK_ORDER`, so they cannot deadlock.
%%% ---------------------------------------------------------------------------

%% ACCEPTED, a test-only command (BT-6442): `exhaust` is not one step but a loop of kills and
%% waits that ends when the class is down, and the model knows where the limit is only for a
%% class that has spent none of it. A `define` in the loop revives the class with a fresh
%% budget (BT-6471) and a `remove` takes it away (the loop then answers `{exhaust, not_down}`),
%% so neither has one answer against it. Locks `define_down` (`define`, `define_killed`,
%% `exhaust`) and `remove_down` (`remove`, `exhaust`). They are two locks, not one, so a
%% `define` and a `remove` of the same class do overlap, which BT-6444 decided (a reload waits
%% for the removal).
%%
%% `lookup` and `resolve` (`ensure_class/1`) overlap `kill` freely: a kill is not a
%% removal, so a lookup during a kill's restart answers the class (BT-6467).
%%
%% `send` overlaps `kill` and `remove` freely (BT-6472): a send that meets a kill of the class
%% answers what the restarted class answers, and one that meets a removal raises
%% `class_not_found`, never a raw `{killed|normal, {gen_server, call, ...}}` exit
%% (`beamtalk_class_dispatch:class_send/3`).
%%
%% NOT A FINDING, a test-only writer (BT-6441): `patch` installs its fun through
%% `beamtalk_test_class_row:install_class_fun/3`, which writes the class-method funs table and
%% the `runtime_fun` flag from the caller, outside the registrar. The flag has one writer, the
%% registrar (`beamtalk_class_shadow_flags` moduledoc), so a second one racing a
%% `define`, `redefine`, `kill` or `remove` is not a state the runtime reaches. `patch` is kept
%% apart from those four and from `exhaust` (a loop of kills); it still overlaps every reader.
%% Lock `patch_write`: `patch`, `define`, `redefine`, `kill`, `remove` and `exhaust`.
%%
%% NOT A FINDING, decided (BT-6484, found by BT-6483): a `define` that overlaps a `kill`
%% of the same class. The define takes effect when its row is there, so to a reader the kill
%% came before the define or after it. No gate: `patch_write` keeps `define` and `kill` apart
%% today (BT-6441), for its own reason, and if that lock narrows they overlap.
%%
%% EXCLUDED, kill-timing (BT-6494): a `kill` of a class that a `rename` is moving, on either
%% name. A kill that lands inside the rename's handler leaves the move half done (the new name
%% registered, the old row not yet dropped), and the rename's answer for it is the caller's
%% retry of a call whose effect is unknown. `rename/2` itself never exits raw on a kill (it
%% resolves and retries as `update_class/2` does; `bt6494_rename_of_killed_class_...` pins
%% it), but the model has no single answer for the overlap. Ordinary use does not kill a class
%% at that moment. Lock `rename_kill`, taken on both names of a `rename` (in name order) and
%% on the name of `kill` and `exhaust`.
%%
%% A `recover` (`recover_class/1`) of a class that a `rename` is moving waits for the rename and
%% answers as before or after it (BT-6501), so it takes no lock against `rename`.
%%
%% EXCLUDED, kill-timing (BT-6505): a `send` to a class that `exhaust` is killing. When a kill
%% lands on the restart the send is waiting for, the send's crash recovery
%% (`beamtalk_class_dispatch_recovery:handle_class_crash_recovery/3`: `restart_class/1`
%% answers `{error, killed}`) and `ensure_available/1` (`{error, killed}` from
%% `recover_class/1`) answer `class_not_found`, though the class still exists. Only kills that
%% land back to back inside a restart reach it; ordinary use does not, and one `kill` during a
%% send is still overlapped (BT-6472). Lock `exhaust_send`: `send`, `construct`,
%% `row` and `exhaust`, on the receiver's name.
-define(LOCK_ORDER, [patch_write, define_down, remove_down, rename_kill, exhaust_send]).

excluding(Name, Locks, Fun) ->
    shared(Name, fun() -> locked(Name, Locks, Fun) end).

%% The gate of a name (BT-6438): every command on the name runs `shared`; `define_killed`
%% runs `exclusive`, alone on its name, so its armed kill hits the class it defines. A name
%% that no command holds is entered at once.
shared(Name, Fun) ->
    Count = gate_count(Name),
    ok = with_lock({?MODULE, gate, Name}, fun() -> counters:add(Count, 1, 1) end),
    try
        Fun()
    after
        counters:sub(Count, 1, 1)
    end.

exclusive(Name, Fun) ->
    Count = gate_count(Name),
    with_lock({?MODULE, gate, Name}, fun() ->
        ok = beamtalk_test_wait:until(fun() -> counters:get(Count, 1) =:= 0 end),
        Fun()
    end).

%% The commands that are running on the name, and the kills of it that have finished.
gate_count(Name) ->
    persistent_term:get({?MODULE, gate_count, Name}).

kills_done(Name) ->
    counters:get(gate_count(Name), 2).

%% EXCLUDED, kill-timing (BT-6505): a send that meets two crashes of its class. A send makes
%% itself again once and then answers a typed error (`docs/development/testing-strategy.md`,
%% the class registry contract), here `class_not_found`, though the class still exists. So that
%% answer is asked again when two kills of the class have finished during the send, and only then.
unless_killed_twice(Name, Send) ->
    Before = kills_done(Name),
    case Send() of
        class_not_found ->
            case kills_done(Name) - Before >= 2 of
                true -> unless_killed_twice(Name, Send);
                false -> class_not_found
            end;
        %% NOT FIXED, kill-timing (BT-6714): a class killed while it restarts, after its new
        %% process took the name and before the registrar recorded the process. A send that found
        %% that process cannot tell whose it was, and answers `class_not_found` for the class
        %% `unknown`. It is asked again. The window goes away with the class process.
        class_unknown ->
            unless_killed_twice(Name, Send);
        Answer ->
            Answer
    end.

locked(Name, Locks, Fun) ->
    Ordered = [L || L <- ?LOCK_ORDER, lists:member(L, Locks)],
    Locked = lists:foldr(
        fun(Lock, Inner) ->
            fun() -> with_lock({?MODULE, Lock, Name}, Inner) end
        end,
        Fun,
        Ordered
    ),
    Locked().

%% BT-6508: the harness's own locks wake a waiter when they are released. `global:trans/3`
%% retried a held lock after a random sleep that doubles up to 8 s, so a command that met a
%% held lock (a `kill` behind a `remove` of the same class) could sleep for seconds after the
%% release: one `kill` was recorded at 22.6 s. A waiter on `beamtalk_fifo_lock` queues and is
%% woken (BT-3994); a holder that dies releases it, as with `global`. Distinct keys only: it is
%% not re-entrant, and no command takes one key twice.
with_lock(Key, Fun) ->
    {ok, Answer} = beamtalk_fifo_lock:with_lock(Key, infinity, Fun),
    Answer.

%% BT-6508: a command that meets a held harness lock waits in the lock's queue and is woken
%% by the release, never in a sleep that outlasts it (`with_lock/2`).
harness_lock_waiter_is_queued_test() ->
    Stop = beamtalk_test_boot:registry(),
    Name = 'BT0162RegLock',
    Parent = self(),
    Holder = spawn_link(fun() ->
        locked(Name, [patch_write], fun() ->
            Parent ! {held, self()},
            receive
                release -> ok
            end
        end)
    end),
    try
        receive
            {held, Holder} -> ok
        end,
        {Waiter, Ref} = spawn_monitor(fun() -> locked(Name, [patch_write], fun() -> ok end) end),
        ok = beamtalk_test_wait:until(
            fun() ->
                lists:member(Waiter, beamtalk_fifo_lock:queue({?MODULE, patch_write, Name}))
            end,
            1000
        ),
        Holder ! release,
        receive
            {'DOWN', Ref, process, Waiter, Reason} -> ?assertEqual(normal, Reason)
        end
    after
        Holder ! release,
        Stop()
    end.

%% What the class builder and a module's load do.
define(Name, Sels) ->
    excluding(Name, [patch_write, define_down], fun() -> define_class(Name, info(Name, Sels)) end).

define_class(Name, Info) ->
    case write(doc_of(Info), fun() -> beamtalk_class_registrar:register(Name, Info) end) of
        {ok, _Pid} -> ok;
        took_effect -> ok;
        Other -> {register, Other}
    end.

doc_of(#{doc := Doc}) -> {doc, Doc}.

%%% ---------------------------------------------------------------------------
%%% A registrar that is killed
%%%
%%% A write that was waiting for the registrar, or running in it, answers
%%% `{error, {registrar_down, _}}` and may have taken effect. The commands ask the hooks in
%%% `setup/1` whether it did. If so the write is done, and what the next commands see is what
%%% the interrupted write and the next registrar have left. If not, it is made again, which is
%%% then the first time: a write that took effect twice would not be one step.
%%% ---------------------------------------------------------------------------

write(Write, Make) ->
    write(Write, Make, 100).

write(Write, Make, Left) when Left > 0 ->
    Answer = Make(),
    case is_registrar_down(Answer) of
        false ->
            Answer;
        true ->
            ok = await_registrar(),
            case has_effect(Write) of
                true -> took_effect;
                false -> write(Write, Make, Left - 1)
            end
    end.

%% NOT FIXED, kill-timing (BT-6711): a class and the registrar that crash together. The class is
%% restarted by a request to the registrar, so a read that needs the class meanwhile answers
%% as if there were no such class. A read made once the next registrar is there finds it. The
%% same goes for a registrar that dies in the middle of a rename: until the next one has
%% finished it, the class answers to neither name. So a read that found nothing, and that met
%% either of the two, is made again. Any other answer is judged as it is, and so is every read
%% of the row alone (`row/1`).
asked(Read) ->
    asked(Read, 100).

asked(Read, Left) when Left > 0 ->
    Before = registrar_state(),
    Answer = Read(),
    case found_nothing(Answer) andalso not is_steady(Before, registrar_state()) of
        true ->
            ok = await_registrar(),
            asked(Read, Left - 1);
        false ->
            Answer
    end.

registrar_state() ->
    Registrar = whereis(beamtalk_class_registrar),
    case ets:lookup(?EFFECTS, ready_registrar) of
        [{_, Registrar}] -> {Registrar, beamtalk_class_registry:unfinished_renames()};
        _ -> starting
    end.

is_steady({Registrar, []}, {Registrar, []}) -> true;
is_steady(_Before, _After) -> false.

found_nothing(Answer) ->
    lists:member(Answer, [
        undefined,
        not_found,
        class_not_found,
        not_registered,
        does_not_understand,
        false,
        registrar_down,
        {recover, {error, unregistered_alive}},
        unregistered_alive,
        {ok, false},
        {ok, []}
    ]).

is_registrar_down({error, {registrar_down, _}}) -> true;
is_registrar_down({error, {class_unavailable, _, Why}}) -> is_registrar_down({error, Why});
%% A class whose rename a killed registrar left: the next one gives it a name again.
is_registrar_down({error, unregistered_alive}) -> true;
is_registrar_down(_) -> false.

%% The write that publishes `View`: the rename that is running, or the definition with its doc.
write_of(#{name := New, doc := Doc}) ->
    Olds = [
        Old
     || Old <- ?FREE,
        lists:member(New, ?FREE),
        Old =/= New,
        beamtalk_class_registry:rename_in_flight(Old) orelse
            lists:keymember(Old, 1, beamtalk_class_registry:unfinished_renames())
    ],
    case Olds of
        [Old] -> {rename, Old, New};
        [] -> {doc, Doc}
    end.

note_effect(Write) ->
    true = ets:insert(?EFFECTS, {Write, done}),
    ok.

has_effect(Write) -> ets:member(?EFFECTS, Write).

arm_registrar_kill(Write, Point) ->
    true = ets:insert(?EFFECTS, {{kill, Write, Point}, armed}),
    ok.

disarm_registrar_kill(Write, Point) ->
    true = ets:delete(?EFFECTS, {kill, Write, Point}),
    ok.

%% Runs in the registrar, and kills it.
take_registrar_kill(Write, Point) ->
    case ets:take(?EFFECTS, {kill, Write, Point}) of
        [] -> ok;
        [_] -> exit(self(), kill)
    end.

%% The registrar answers again. Its supervisor is asked first: it has then handled the death.
await_registrar() ->
    case beamtalk_class_registrar:sync(1000) of
        ok ->
            ok;
        {error, _} ->
            _ = supervisor:which_children(registrar_supervisor()),
            beamtalk_test_wait:until(fun() -> beamtalk_class_registrar:sync(1000) =:= ok end)
    end,
    note_ready().

%% A registrar holds its name before `init/1` has run, so a process under the name is not yet
%% one that has repaired what the last one left. One that has answered is.
note_ready() ->
    Registrar = whereis(beamtalk_class_registrar),
    true = ets:insert(?EFFECTS, {ready_registrar, Registrar}),
    ok.

registrar_supervisor() -> persistent_term:get({?MODULE, registrar_supervisor}).

kill_registrar() ->
    case whereis(beamtalk_class_registrar) of
        Pid when is_pid(Pid) -> ok = beamtalk_test_proc:kill_and_wait(Pid);
        undefined -> ok
    end,
    await_registrar().

%% A definition whose registrar is killed right before, or right after, it writes the row. A
%% class that is down is skipped, as by `define_killed/2`: the restart history that the
%% definition clears after the row would stay.
define_interrupted(Name, Sels, Point) ->
    excluding(Name, [patch_write, define_down], fun() ->
        Info = info(Name, Sels),
        case is_down(Name) of
            true ->
                skipped;
            false ->
                interrupted(doc_of(Info), Point, fun() ->
                    beamtalk_class_registrar:register(Name, Info)
                end)
        end
    end).

%% The registrar can be killed by another command first, so the write is made until it has been
%% killed at `Point`.
interrupted(Write, Point, Make) ->
    ok = arm_registrar_kill(Write, Point),
    interrupted(Write, Point, Make, 100).

interrupted(Write, Point, Make, Left) when Left > 0 ->
    Answer = Make(),
    IsArmed = ets:member(?EFFECTS, {kill, Write, Point}),
    case is_registrar_down(Answer) of
        true when IsArmed ->
            %% Another command killed the registrar first. When the row is there all the same (the
            %% next registrar finishes a rename), the write was interrupted after it.
            ok = await_registrar(),
            case has_effect(Write) of
                true ->
                    ok = disarm_registrar_kill(Write, Point),
                    registrar_down;
                false ->
                    interrupted(Write, Point, Make, Left - 1)
            end;
        true ->
            ok = await_registrar(),
            registrar_down;
        false ->
            ok = disarm_registrar_kill(Write, Point),
            Answer
    end.

%% `define_killed`: a define whose class process is killed after the row is published and
%% before the define has answered (the hook in `setup/1`). The definition is complete, so the
%% define answers `ok`, and the class has crashed: what follows is what follows a `kill`. On a
%% name that is there no process is started, and none is killed.
define_killed(Name, Sels) ->
    exclusive(Name, fun() ->
        locked(Name, [define_down], fun() ->
            %% A class that is down is skipped: `quiesce/1` would wait for a restart that
            %% the limit refuses.
            skip_if_down(Name, fun() ->
                define_killed_armed(Name, Sels)
            end)
        end)
    end).

define_killed_armed(Name, Sels) ->
    quiesce(Name),
    IsThere = beamtalk_class_registry:whereis_class(Name) =/= undefined,
    IsThere orelse arm_kill(Name),
    Info = info(Name, Sels),
    try write(doc_of(Info), fun() -> beamtalk_class_registrar:register(Name, Info) end) of
        {ok, _Pid} when IsThere -> ok;
        {ok, Pid} ->
            %% Another command killed the registrar right after the row, so the define was made
            %% again and only updated the class: the hook, on a first define, has not run.
            ok = take_kill(Name),
            killed(Name, Pid);
        took_effect when IsThere -> ok;
        %% Another command killed the registrar between the row and the hook that kills the class.
        took_effect ->
            kill_class(Name);
        Other ->
            {register, Other}
    after
        disarm_kills(Name)
    end.

%% A kill that an earlier command made may still be restarting the class (the monitor
%% restarts a backed class eagerly), and the restart would spend the armed kills: wait
%% until the class is live or its row is gone.
quiesce(Name) ->
    ok = await_registrar(),
    beamtalk_test_wait:sync(beamtalk_class_monitor),
    await_class(Name, quiesce, fun() ->
        is_pid(beamtalk_class_registry:whereis_class(Name)) orelse
            beamtalk_class_metadata:lookup_owner(Name) =:= not_found orelse
            begin
                %% BY DESIGN: as in `is_restarted/3`. The registrar can have died before this.
                _ = recover_class(Name),
                false
            end
    end).

%% Park points (BT-6512): the next process that reaches `Point` for `Name` tells the caller
%% `{parked, Name, Pid}` and waits for `{release, Name}`. The points are calls the registrar
%% makes into `beamtalk_class_publish` (the hooks in `setup/1`): `publish_class` (a define or a
%% rename, after it took the name and before the row is there) and `register_xref` (a first
%% define, after the row is there and before it has answered).
park(Point, Name) ->
    persistent_term:put({?MODULE, park, Point, Name}, self()),
    ok.

take_park(Point, Name) ->
    case persistent_term:get({?MODULE, park, Point, Name}, none) of
        none ->
            ok;
        Waiter ->
            persistent_term:erase({?MODULE, park, Point, Name}),
            Waiter ! {parked, Name, self()},
            %% sleep: bounded, under EUnit's 5 s case timeout, so a case that fails before
            %% its release reports its own error and leaves no class process parked.
            receive
                {release, Name} -> ok
            after 4000 -> ok
            end
    end.

disarm_parks(Name) ->
    [
        persistent_term:erase({?MODULE, park, P, Name})
     || P <- [register_xref, publish_class]
    ],
    ok.

arm_kill(Name) ->
    persistent_term:put({?MODULE, kills, Name}, true).

disarm_kills(Name) ->
    persistent_term:erase({?MODULE, kills, Name}),
    ok = disarm_parks(Name),
    ok.

%% The class `Name` is killed when the registrar reaches `register_xref/2` while it is armed.
take_kill(Name) ->
    case persistent_term:erase({?MODULE, kills, Name}) of
        true -> beamtalk_test_proc:kill_and_wait(beamtalk_class_registry:whereis_class(Name));
        false -> ok
    end.

%% The check and the command are one step, under the lock `exhaust` holds.
skip_if_down(Name, Fun) ->
    case is_down(Name) of
        true -> ok;
        false -> Fun()
    end.

redefine(Name, Sels) ->
    excluding(Name, [patch_write], fun() -> redefine_class(Name, Sels) end).

redefine_class(Name, Sels) ->
    Info = info(Name, Sels),
    case write(doc_of(Info), fun() -> update(Name, Info) end) of
        {ok, _} -> ok;
        took_effect -> ok;
        not_found -> not_found;
        down -> down;
        Other -> {update_class, Other}
    end.

%% `update_class/2` documents two answers for a class that is not there:
%% `class_not_found` when there is no row, and `class_unavailable` when the class has a
%% row and "cannot be recovered". A killed class that has no backing module is the
%% second answer until the monitor removes its row (BT-4646), so in the recovery window
%% (`{no_module_for_class, Name}`, or `{module_less_class_removed, Name}` once the
%% monitor has removed it; both are documented on `beamtalk_class_registry:restart_class/1`)
%% the class is not found for the model's purposes.
%% This is a contract gap, not a runtime bug (decision 6): the function's own
%% documentation lists this answer.
update(Name, Info) ->
    after_removal(Name, fun() ->
        unavailable(Name, beamtalk_object_class:update_class(Name, maps:remove(module, Info)))
    end).

%% The answer of a by-name write (`update_class/2`, `rename/2`) for a class that is not there.
unavailable(Name, Answer) ->
    case Answer of
        {error, {class_not_found, Name}} ->
            not_found;
        {error, {class_unavailable, Name, Why}} when
            Why =:= {no_module_for_class, Name};
            Why =:= {module_less_class_removed, Name};
            %% A removal that has marked the class (BT-6427) and not yet finished: the class
            %% is on its way out, which `restart_class/1` documents as `class_being_removed`.
            Why =:= {class_being_removed, Name}
        ->
            not_found;
        %% Documented on `update_class/2`: the class exists and its restart limit is spent.
        {error, {class_unavailable, Name, {restart_limit, Name, _, _}}} ->
            down;
        Other ->
            Other
    end.

%% `renameTo:` on a dynamic class (ADR 0114): the class process takes the new name in place. Both
%% names are shared for the command, so an armed `define_killed` waits for it. An answer that
%% says the rename found no class, or no free target, has had no effect.
rename(Old, New) ->
    renaming(Old, New, fun() -> rename_class(Old, New) end).

renaming(Old, New, Fun) ->
    [Low, High] = lists:sort([Old, New]),
    shared(Old, fun() ->
        shared(New, fun() ->
            locked(Low, [rename_kill], fun() -> locked(High, [rename_kill], Fun) end)
        end)
    end).

rename_class(Old, New) ->
    ok = forget_effect({rename, Old, New}),
    rename_answer(
        Old, New, write({rename, Old, New}, fun() -> beamtalk_object_class:rename(Old, New) end)
    ).

rename_answer(Old, New, Answer) ->
    case Answer of
        {ok, _Pid} -> ok;
        took_effect -> ok;
        registrar_down -> registrar_down;
        {error, {already_registered, New}} -> not_renamed;
        Other -> rename_answer(unavailable(Old, Other))
    end.

%% A rename whose registrar is killed right before, or right after, it writes the new row.
rename_interrupted(Old, New, Point) ->
    renaming(Old, New, fun() ->
        ok = forget_effect({rename, Old, New}),
        rename_answer(
            Old,
            New,
            interrupted({rename, Old, New}, Point, fun() ->
                beamtalk_object_class:rename(Old, New)
            end)
        )
    end).

forget_effect(Write) ->
    true = ets:delete(?EFFECTS, Write),
    ok.

%% An answer that says the rename found no class has had no effect; a class that is down
%% likewise (`rename/2` restarts nothing past the limit).
rename_answer(not_found) -> not_renamed;
rename_answer(down) -> not_renamed;
rename_answer(Other) -> {rename, Other}.

remove(Name) ->
    excluding(Name, [patch_write, remove_down], fun() -> remove_class(Name) end).

%% The runtime's removal order: unwatch, then the class removal's own stop
%% (`stop_class_gen_server/2`, which tolerates a class that dies first, BT-6420). A class
%% that is already dead has its registration removed directly, as that stop does.
remove_class(Name) ->
    %% `removeFromSystem` marks the class first (BT-6427), so that a lazy restart that is
    %% part-way through cannot revive it, and unmarks when the removal is done.
    ok = beamtalk_class_removal:mark(Name),
    try
        ok = beamtalk_class_monitor:unwatch(Name),
        ok = beamtalk_constructor_owner:stop_all(Name),
        ok = stop_class(Name),
        %% The row is gone: record that this removal took effect (BT-6518).
        beamtalk_class_removal:row_dropped(Name)
    after
        beamtalk_class_removal:unmark(Name)
    end.

%% NOT FIXED, kill-timing (BT-6711): a registrar killed after it has started the process of a
%% crash restart, and before it has written its row. A removal then stops that process, and the
%% row, which is still the crashed process's, stays. In the runtime the removal unloads the
%% class's module next, and the next look at the class drops a row that has no module. The
%% pool's modules stay loaded, so here the removal is made again.
stop_class(Name) ->
    ok = await_registrar(),
    Before = registrar_state(),
    case beamtalk_class_registry:whereis_class(Name) of
        Pid when is_pid(Pid) ->
            beamtalk_behaviour_intrinsics:stop_class_gen_server(Name, Pid);
        undefined ->
            %% A restart can register the name between the look-up and the teardown:
            %% stop the replacement, as the runtime's own removal does.
            case remove_dead(Name) of
                {alive, Revived} ->
                    beamtalk_behaviour_intrinsics:stop_class_gen_server(Name, Revived);
                _ ->
                    ok
            end
    end,
    case
        beamtalk_class_metadata:is_published(Name) andalso
            not is_steady(Before, registrar_state())
    of
        true ->
            ok = await_registrar(),
            stop_class(Name);
        false ->
            ok
    end.

%% Made again when the registrar died and there is a row.
remove_dead(Name) ->
    Answer = beamtalk_object_class_teardown:remove_dead_class_registration(
        Name, maps:get(Name, ?MODS, undefined)
    ),
    case is_registrar_down(Answer) of
        false ->
            Answer;
        true ->
            ok = await_registrar(),
            case beamtalk_class_metadata:is_published(Name) of
                true -> remove_dead(Name);
                false -> ok
            end
    end.

kill(Name) ->
    excluding(Name, [patch_write, rename_kill], fun() -> kill_class(Name) end).

kill_class(Name) ->
    case beamtalk_class_registry:whereis_class(Name) of
        Pid when is_pid(Pid) ->
            ok = beamtalk_test_proc:kill_and_wait(Pid),
            ok = counters:add(gate_count(Name), 2, 1),
            killed(Name, Pid);
        undefined ->
            ok
    end.

%% `Pid`, the process of `Name`, has been killed.
killed(Name, Pid) ->
    case form() of
        settled -> settle(Name, Pid);
        recovery_window -> ok
    end.

%% Spend the whole restart budget of a class (BT-6442): kill it, wait for the restart, and
%% again, until a kill is not restarted because the limit is spent. The class is then down:
%% it has a row, no process, and `recover_class/1` answers the restart-limit error. Held
%% under `define_down` and `remove_down`, so no `define` or `remove` meets a class half way to down. A
%% reader may overlap it: a kill is not a removal (BT-6467), so a reader answers the class
%% until it is down and the down answer after, and a reader's own restart only spends a
%% slot sooner. Both forms of `kill/1` end here the same way, because every kill is waited for.
exhaust(Name) ->
    excluding(Name, [patch_write, define_down, remove_down, rename_kill, exhaust_send], fun() ->
        exhaust_class(Name, 10)
    end).

exhaust_class(Name, 0) ->
    {exhaust, not_down, Name};
exhaust_class(Name, Left) ->
    ok = await_registrar(),
    Before = registrar_state(),
    case beamtalk_class_registry:whereis_class(Name) of
        Pid when is_pid(Pid) ->
            ok = beamtalk_test_proc:kill_and_wait(Pid),
            await_class(Name, exhaust, fun() -> is_restarted(Name, Pid, Before) end),
            exhaust_class(Name, Left - 1);
        undefined ->
            case is_down(Name) of
                true ->
                    %% The monitor has seen the last 'DOWN' and given up; nothing is queued.
                    beamtalk_test_wait:sync(beamtalk_class_monitor),
                    ok;
                false ->
                    %% A restart is on its way: wait for it, then kill that process.
                    await_class(Name, exhaust, fun() ->
                        is_restarted(Name, undefined, Before)
                    end),
                    exhaust_class(Name, Left - 1)
            end
    end.

%% Whether another process than `Old` is there, or the class is gone or down.
%%
%% BY DESIGN (BT-6711): a class process that dies before a registrar that was killed right
%% after the row could have it watched is not restarted by the monitor. The class is then a
%% crashed one that the next look-up restarts, so look it up once the registrar has died.
is_restarted(Name, Old, Before) ->
    case beamtalk_class_registry:whereis_class(Name) of
        Pid when is_pid(Pid), Pid =/= Old ->
            true;
        _ ->
            IsGoneOrDown = gone_or_down(Name),
            %% The next poll judges what the look-up did.
            IsGoneOrDown orelse is_steady(Before, registrar_state()) orelse recover_class(Name),
            IsGoneOrDown
    end.

%% `ensure_class/1` with the reason: a class that is down answers the restart-limit
%% error, which is not the answer for a class that is not there (BT-6442). The other
%% reasons are the ones `update/2` folds into "not found".
recover(Name) ->
    shared(Name, fun() ->
        after_removal(Name, fun() -> asked(fun() -> recover_class(Name) end) end)
    end).

recover_class(Name) ->
    case beamtalk_class_registry:recover_class(Name) of
        {ok, _Pid} -> ok;
        {error, not_registered} -> not_registered;
        {error, {restart_limit, Name, _, _}} -> down;
        {error, {no_module_for_class, Name}} -> not_registered;
        {error, {module_less_class_removed, Name}} -> not_registered;
        {error, {class_being_removed, Name}} -> not_registered;
        {error, {registrar_down, _}} -> registrar_down;
        Other -> {recover, Other}
    end.

%% The pull-request form: return once the class is a live (new) process again, or its
%% row is gone. Nothing here resolves the class, so only the monitor restarts it.
settle(Name, Old) ->
    await_class(Name, settle, fun() ->
        case beamtalk_class_registry:whereis_class(Name) of
            Pid when is_pid(Pid) -> Pid =/= Old;
            undefined -> gone_or_down(Name)
        end
    end).

%% A wait for a class's restart (`quiesce/1`, `exhaust_class/2`, `settle/2`). A timeout
%% raises `{class_wait_timeout, Where, Name, State}` with what the runtime holds for the class
%% (`class_state/1`), so the counterexample of a hang classifies it (BT-6489): a class left
%% dead with restarts left, one down too early, or a monitor that is stuck.
await_class(Name, Where, Pred) ->
    try beamtalk_test_wait:until(Pred) of
        Answer -> Answer
    catch
        error:{wait_timeout, _} ->
            erlang:error({class_wait_timeout, Where, Name, class_state(Name)})
    end.

class_state(Name) ->
    Mon = whereis(beamtalk_class_monitor),
    #{
        pid => beamtalk_class_registry:whereis_class(Name),
        row => beamtalk_class_metadata:lookup_owner(Name),
        restart_limit => beamtalk_class_restart_limit:check(Name),
        being_removed => beamtalk_class_removal:in_progress(Name),
        monitor => monitor_state(Mon, Name)
    }.

%% Whether the monitor watches the class, or, if it does not answer, where it is stuck.
monitor_state(undefined, _Name) ->
    not_running;
monitor_state(Mon, Name) ->
    %% White-box: the monitor's `refs` (monitor ref to class name), as in `no_effect/2`;
    %% with a short timeout, because a stuck monitor is one of the answers.
    try sys:get_state(Mon, 1000) of
        State -> #{watched => [N || N <- maps:values(element(3, State)), N =:= Name]}
    catch
        exit:{timeout, _} ->
            #{
                stuck => erlang:process_info(Mon, current_stacktrace),
                queue => erlang:process_info(Mon, message_queue_len)
            }
    end.

%% No process, and no restart coming: the row is gone, or the restart limit is spent, so
%% the class is down (BT-6442). A restart on its way has not spent its slot yet (`record/1`
%% runs after the start), so a class that is about to come back is not down.
gone_or_down(Name) ->
    beamtalk_class_metadata:lookup_owner(Name) =:= not_found orelse
        beamtalk_class_restart_limit:check(Name) =/= ok.

%% Down: its row is there, no process holds the name, and the restart limit is spent.
is_down(Name) ->
    beamtalk_class_registry:whereis_class(Name) =:= undefined andalso
        beamtalk_class_metadata:lookup_owner(Name) =/= not_found andalso
        beamtalk_class_restart_limit:check(Name) =/= ok.

lookup(Name) ->
    shared(Name, fun() -> ensure_class(Name) end).

ensure_class(Name) ->
    after_removal(Name, fun() ->
        asked(fun() -> beamtalk_class_registry:ensure_class(Name) end)
    end).

%% NOT FIXED, kill-timing (BT-6711): a class that crashes while it is being removed. The
%% removal's mark refuses the restart, so a look-up answers "no such class" from the mark on,
%% though a restart that was already running can still bring the class back until the removal
%% has dropped the row. A send waits for the removal (`ensure_available/1`, BT-6499); a look-up
%% does not. So a "not there" given while the row is there and its removal runs is asked again
%% once the removal is over.
after_removal(Name, Ask) ->
    Answer = Ask(),
    case
        found_nothing(Answer) andalso
            beamtalk_class_removal:in_progress(Name) andalso
            beamtalk_class_metadata:is_published(Name)
    of
        true ->
            ok = beamtalk_class_removal:await(Name),
            after_removal(Name, Ask);
        false ->
            Answer
    end.

%% A message sent to the class by the normal dispatch path (BT-6441). `dynamic` is
%% `beamtalk_message_dispatch:send/3`. `static` is what a compiled class-literal send does
%% (`keyed_static_send_doc`): the target in the class's static-call map, else the miss path
%% (`static_call_target/4`), else the dynamic send. A hit calls the compiled function
%% itself, so a stale map shows as an answer the class does not give.
send(Name, Sel, Via) ->
    excluding(Name, [exhaust_send], fun() ->
        answered(Name, fun() -> send_class(Name, Sel, Via) end)
    end).

send_class(Name, Sel, Via) ->
    try beamtalk_class_registry:ensure_available(Name) of
        undefined ->
            class_not_found;
        _Pid ->
            Obj = beamtalk_class_object:new(Name),
            case Via of
                dynamic -> send_dynamic(Obj, Sel);
                static -> send_static(Name, Obj, Sel)
            end
    catch
        error:Raised -> raised_send(Raised)
    end.

%% The answer of a send to the class that `Name` stands for, or `moved_on`.
answered(Name, Send) ->
    Before = stands_for(Name),
    Answer = unless_killed_twice(Name, fun() -> asked(Send) end),
    case moved_on(Name, Before, stands_for(Name)) of
        true -> moved_on;
        false -> Answer
    end.

moved_on(_Name, not_found, _After) -> false;
moved_on(Name, {Name, _}, not_found) -> false;
moved_on(Name, {Name, Was}, {Now, Is}) -> Now =/= Name andalso Is =/= Was;
%% Renamed away before the send began: it finds no class of the name.
moved_on(_Name, {_Now, _Is}, _After) -> false.

%% The name and the definition of the class that `Name` stands for.
stands_for(Name) ->
    case beamtalk_class_registry:current_name(Name) of
        {ok, Now} ->
            case beamtalk_class_metadata:snapshot(Now) of
                {ok, Found} -> {Now, row_facts(Now, Found)};
                not_found -> not_found
            end;
        not_found ->
            not_found
    end.

send_dynamic(Obj, Sel) ->
    try
        beamtalk_message_dispatch:send(Obj, Sel, [])
    catch
        error:Raised -> raised_send(Raised)
    end.

%% The two raises a send to a class makes that the model knows. Anything else is not an
%% answer, so it re-raises.
raised_send(#{error := #beamtalk_error{kind = does_not_understand}}) ->
    does_not_understand;
raised_send(#{error := #beamtalk_error{kind = class_not_found, class = unknown}}) ->
    class_unknown;
raised_send(#{error := #beamtalk_error{kind = class_not_found} = E}) ->
    not_found_or_down(E);
raised_send(#{
    error := #beamtalk_error{
        kind = class_unavailable, details = #{reason := {registrar_down, _}}
    }
}) ->
    registrar_down;
%% The class is between its two names, because the registrar that renamed it died. As for
%% `recover_class/1`, the send is made again once the next registrar has finished the rename
%% (`asked/1`), and it is wrong with a registrar that nothing happened to.
raised_send(#{
    error := #beamtalk_error{
        kind = class_unavailable, details = #{reason := unregistered_alive}
    }
}) ->
    unregistered_alive;
raised_send(Other) ->
    erlang:error(Other).

send_static(Name, Obj, Sel) ->
    try
        send_static_1(Name, Obj, Sel)
    catch
        error:Raised -> raised_send(Raised)
    end.

send_static_1(Name, Obj, Sel) ->
    Module = maps:get(Name, ?MODS, ?STATIC_NO_MODULE),
    Fun = list_to_atom("class_" ++ atom_to_list(Sel)),
    Tag = beamtalk_class_registry:class_object_tag(Name),
    Key = {Module, Fun, Tag},
    Ref =
        case persistent_term:get(beamtalk_class_shadow_flags:static_calls_key(Tag), #{}) of
            #{Key := Hit} -> Hit;
            _ -> beamtalk_class_shadow_flags:static_call_target(Key, Name, Sel, 1)
        end,
    case Ref of
        false -> send_dynamic(Obj, Sel);
        _ -> Module:Fun(Ref)
    end.

%% An ADR 0084 live patch: a runtime fun shadows a compiled class-side method of a backed
%% class (`beamtalk_test_class_row:install_class_fun/3`: the class-method funs table and a
%% republished row, the shadow flag raised first). A later definition, an edit of the doc, a
%% removal or a restart drops it. Skipped (`skipped`) when no backed class holds the name or the module does not
%% compile the selector.
patch(Name, Sel) ->
    excluding(Name, [patch_write], fun() -> patch_class(Name, Sel) end).

patch_class(Name, Sel) ->
    case backed(Name) andalso lists:member(Sel, maps:get(Name, ?COMPILED)) of
        false ->
            skipped;
        true ->
            case published_class(Name) of
                undefined ->
                    skipped;
                Pid ->
                    Fun = fun(_ClassSelf) -> {ran, patched, Name, Sel} end,
                    beamtalk_test_class_row:install_class_fun(Pid, Sel, Fun)
            end
    end.

%% The class's process once its row is there. A restart that has started the process has still
%% to publish the row, which this second writer would then overwrite with the dead
%% incarnation's; and when the registrar is killed before that, the next one drops the process.
published_class(Name) ->
    case ensure_class(Name) of
        undefined ->
            undefined;
        Pid ->
            ok = await_registrar(),
            case beamtalk_class_metadata:lookup_owner(Name) of
                {ok, Pid} -> Pid;
                _ -> published_class(Name)
            end
    end.

%% `Foo respondsTo:`: the runtime resolves the name itself.
responds(Name, Sel) ->
    shared(Name, fun() ->
        asked(fun() -> can_understand(Name, Sel) end)
    end).

can_understand(Name, Sel) ->
    try
        beamtalk_behaviour_intrinsics:classCanUnderstandFromName(Name, Sel)
    catch
        error:Reason:Stack ->
            case beamtalk_error:extract_beamtalk_error(Reason, 3) of
                #beamtalk_error{kind = class_not_found} = E -> not_found_or_down(E);
                _ -> erlang:raise(error, Reason, Stack)
            end
    end.

%% `Foo >> #sel`: the runtime resolves the name itself; an unknown class raises.
method_at(Name, Sel) ->
    shared(Name, fun() ->
        asked(fun() ->
            try beamtalk_method_resolver:resolve(Name, Sel) of
                nil -> {ok, false};
                _Method -> {ok, true}
            catch
                error:Raised -> raised_not_found(Raised)
            end
        end)
    end).

%% A class that is down raises the restart-limit error, a `class_not_found` that carries it
%% (BT-6490); a class that is not there raises the plain one.
not_found_or_down(Error) ->
    case beamtalk_class_restart_limit:is_limit_error(Error) of
        true -> down;
        false -> class_not_found
    end.

%% The raise `>>` makes for a class that is not there: a `does_not_understand` error.
%% Anything else is not an answer the model knows, so it re-raises.
raised_not_found(#{error := #beamtalk_error{kind = does_not_understand}}) -> not_found;
raised_not_found(#{error := #beamtalk_error{kind = class_not_found} = E}) -> not_found_or_down(E);
raised_not_found(Other) -> erlang:error(Other).

%% Resolve: the class object a caller would hold.
resolve(Name) ->
    shared(Name, fun() ->
        case ensure_class(Name) of
            undefined -> undefined;
            _Pid -> beamtalk_class_object:new(Name)
        end
    end).

%% Every reader of a class object reads BY NAME (BT-6432): it resolves the object's name
%% with `ensure_class/1` and answers for whichever class holds the name now, so a killed
%% class is recovered and a gone one raises `class_not_found`. None exits `noproc`; an exit
%% fails the case. `allMethods` walks the hierarchy by name too (`all_selectors/2`).
class_methods(undefined) ->
    unresolved;
class_methods(Obj) ->
    shared(element(2, Obj), fun() ->
        await_crash_removal(Obj),
        held_read(fun() -> lists:usort(beamtalk_behaviour_intrinsics:classMethods(Obj)) end)
    end).

class_local_methods(undefined) ->
    unresolved;
class_local_methods(Obj) ->
    shared(element(2, Obj), fun() ->
        await_crash_removal(Obj),
        held_read(fun() -> lists:usort(beamtalk_behaviour_intrinsics:classLocalMethods(Obj)) end)
    end).

class_includes(undefined, _Sel) ->
    unresolved;
class_includes(Obj, Sel) ->
    shared(element(2, Obj), fun() ->
        await_crash_removal(Obj),
        held_read(fun() -> beamtalk_behaviour_intrinsics:classIncludesSelector(Obj, Sel) end)
    end).

%% A message sent to a class object from an earlier `resolve` (ADR 0167 §2), by the normal
%% dispatch path. The locks are those of `send/3`, on the name the object holds.
send_held(undefined, _Sel) ->
    unresolved;
send_held(Obj, Sel) ->
    to_held(Obj, fun() -> send_dynamic(Obj, Sel) end).

%% A constructor sent the same way. The table it makes belongs to the class that answers.
construct_held(undefined) ->
    unresolved;
construct_held(Obj) ->
    to_held(Obj, fun() -> send_constructor(Obj) end).

to_held(Obj, Send) ->
    Name = beamtalk_class_object:name(Obj),
    excluding(Name, [exhaust_send], fun() ->
        answered(Name, Send)
    end).

%% `{ok, Answer}` or `class_not_found`; any other exit or error fails the case.
held_read(Read) ->
    asked(fun() -> held_read_once(Read) end).

%% NOT FIXED, kill-timing (BT-6711): a held class object of a class that was renamed, that then
%% crashed, and that has no module. Until the crashed class is removed the object leads to its
%% name, and a read that started then can answer from a class that another process defines
%% under that name (`beamtalk_class_removal:removed_since/2` counts `removeFromSystem` only).
%% It ends with the class process (BT-6714). So the read starts once the crashed class is gone.
await_crash_removal({_, Held}) ->
    beamtalk_test_wait:until(fun() ->
        case beamtalk_class_registry:current_name(Held) of
            {ok, Now} when Now =/= Held ->
                IsCrashed = beamtalk_class_registry:is_gone_without_module(Now) =/= false,
                IsCrashed andalso ensure_class(Now),
                not IsCrashed;
            _ ->
                true
        end
    end).

held_read_once(Read) ->
    try
        {ok, Read()}
    catch
        error:Reason:Stack ->
            case beamtalk_error:extract_beamtalk_error(Reason, 3) of
                #beamtalk_error{kind = class_not_found} = E -> not_found_or_down(E);
                _ -> erlang:raise(error, Reason, Stack)
            end
    end.

%%% ---------------------------------------------------------------------------
%%% The row, and what constructors make (ADR 0167)
%%% ---------------------------------------------------------------------------

%% Reads of the class's row, as every reader makes them, with nothing resolved or restarted.
%% The definition of a pool class says the same thing in several columns (`info/2`), so a row
%% that mixes two definitions disagrees with itself: `torn`.
%% `exhaust` kills several times, and its first restart already drops the doc of a definition.
%%
%% BY DESIGN (BT-6544): a rename writes the new row before it drops the old one, so for a moment
%% both names have a row, and two reads could see the class under the new name and then under the
%% old one. A row read while a rename runs is checked for being whole, and read again after it.
row(Name) ->
    excluding(Name, [exhaust_send], fun() -> read_row(Name, 100) end).

read_row(Name, Left) when Left > 0 ->
    Row = read_whole(Name, ?ROW_READS),
    Renaming = [Old || Old <- ?FREE, beamtalk_class_registry:rename_in_flight(Old)],
    IsLeft = beamtalk_class_registry:unfinished_renames() =/= [],
    case Row of
        {torn, _} ->
            Row;
        _ when Renaming =:= [], not IsLeft ->
            Row;
        _ ->
            lists:foreach(fun beamtalk_class_registry:await_rename/1, Renaming),
            ok = await_registrar(),
            read_row(Name, Left - 1)
    end.

%% Many reads in a row, because a row that is torn is so for a moment only: the first torn one,
%% else the last.
read_whole(Name, Left) ->
    Row =
        case beamtalk_class_metadata:snapshot(Name) of
            not_found -> not_found;
            {ok, Found} -> row_facts(Name, Found)
        end,
    case Row of
        {torn, _} -> Row;
        _ when Left > 1 -> read_whole(Name, Left - 1);
        _ -> Row
    end.

row_facts(Name, Row) ->
    #{instance_methods := Methods, selectors := ClassSide, instance_variables := Fields} = Row,
    Sels = lists:sort(Methods),
    Read = read_doc(maps:get(doc, Row)),
    Agrees =
        case backed(Name) of
            true -> Fields =:= [] andalso Sels =:= maps:get(Name, ?COMPILED);
            false -> Fields =:= Sels andalso (Read =:= edited orelse Read =:= {defined, Sels})
        end,
    case Agrees andalso lists:sort(ClassSide) =:= lists:sort([?CONSTRUCTOR | Sels]) of
        true -> {row, Sels, Read};
        false -> {torn, Row}
    end.

read_doc(Doc) when is_binary(Doc) ->
    case binary:split(Doc, <<"#">>) of
        [<<"edited">>, _] ->
            edited;
        [Sels, _] ->
            {defined, [binary_to_atom(S) || S <- binary:split(Sels, <<",">>, [global, trim])]}
    end;
read_doc(_) ->
    none.

%% `Foo classDoc:` reads the class's whole row and writes it back with another doc, in the
%% registrar. An edit that ran beside a definition would put the old definition back. For a
%% backed class it is kept apart from `patch`, which writes the row too.
set_doc(Name) ->
    Locks = [patch_write || backed(Name)],
    excluding(Name, Locks, fun() ->
        Doc = doc(<<"edited">>),
        case write({doc, Doc}, fun() -> beamtalk_class_registrar:set_doc(Name, Doc) end) of
            ok -> ok;
            took_effect -> ok;
            {error, class_not_found} -> not_found;
            Other -> {set_doc, Other}
        end
    end).

%% A constructor sent to the class by the normal dispatch path. It runs in the class's
%% constructor owner and makes a table there: `{made, Table, Key}`.
construct(Name) ->
    excluding(Name, [exhaust_send], fun() ->
        answered(Name, fun() -> construct_once(Name) end)
    end).

construct_once(Name) ->
    try
        case beamtalk_class_registry:ensure_available(Name) of
            undefined ->
                class_not_found;
            _Pid ->
                send_constructor(beamtalk_class_object:new(Name))
        end
    catch
        error:Raised ->
            raised_send(Raised)
    end.

send_constructor(Obj) ->
    try
        beamtalk_message_dispatch:send(Obj, ?CONSTRUCTOR, [beamtalk_class_object:name(Obj)])
    catch
        error:#{
            error := #beamtalk_error{
                kind = class_unavailable, details = #{reason := {constructor_owner, killed}}
            }
        } ->
            owner_killed;
        error:Raised ->
            raised_send(Raised)
    end.

%% The body of every pool class's constructor.
make() ->
    case beamtalk_constructor_owner:is_owner() of
        true ->
            Key = beamtalk_test_unique:id(),
            Table = ets:new(?MADE, [public]),
            true = ets:insert(Table, {key, Key}),
            {made, Table, Key};
        false ->
            {not_in_an_owner, self()}
    end.

%% Kill the constructor owner of the class, if it has one. A table that the owner has not given
%% its heir yet dies with it (`beamtalk_constructor_owner`: a table that was hidden by the
%% deletion of another is found once the owner is idle), so that is waited for.
kill_owner(Name) ->
    shared(Name, fun() ->
        case beamtalk_constructor_owner:lookup(Name) of
            {ok, Owner} ->
                ok = beamtalk_test_wait:until(fun() ->
                    [
                        T
                     || T <- ets:all(),
                        ets:info(T, owner) =:= Owner,
                        ets:info(T, heir) =:= none
                    ] =:= []
                end),
                beamtalk_test_proc:kill_and_wait(Owner);
            not_found ->
                ok
        end
    end).

read_made({made, Table, Key}) ->
    try ets:lookup(Table, key) of
        [{key, Key}] -> kept;
        Other -> {not_kept, Other}
    catch
        error:badarg ->
            %% BY DESIGN: a removal stops the owner before it drops the row, because what a
            %% constructor linked may still run the class's code. So the tables go first, and
            %% `gone` is the answer once the removal is done.
            lists:foreach(fun beamtalk_class_removal:await/1, ?NAMES),
            gone
    end;
read_made(_) ->
    unresolved.
